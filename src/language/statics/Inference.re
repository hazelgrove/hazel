open Util;

/* A single collection over a nest. Close each unit on the way out.
   Only the outermost walk is replayed, with the answers for the whole
   nest. Nothing is shared between calls to statics. */
type unit_ = {
  mutable roots: Id.Map.t(Solver.root),
  mutable literals: Id.Set.t,
  mutable heads: Id.Map.t(lazy_t(option(Typ.t))),
  mutable facts: list(Solver.comparison),
};
type book = {
  /* Answers of enclosing functions, read only across a boundary.
     A caller never gets a reference it can use to revise them. */
  lexical: Id.Map.t(Solver.answer),
  mutable joined: Id.Map.t(Known.t),
  mutable continued: Ctx.TyVarMap.t(list(Thing.t)),
  mutable selected: Id.Map.t(list(list(Grammar.type_part))),
  mutable captured: list(unit_),
  mutable neighbors: Id.Map.t(Typ.t),
  mutable labels: Id.Map.t(TupleEntry.slot),
  /* Written slots whose binder has not been exposed yet. */
  mutable waiting: Id.Map.t(Solver.root),
  /* Do not anticipate a head again after other demands disproved it. */
  mutable postponed: Id.Set.t,
  mutable introductions: Id.Set.t,
  mutable answers: Id.Map.t(Solver.answer),
  mutable replay: bool,
  detached: bool,
  mutable active: bool,
  mutable named_holes: bool,
  /* A missing definition can be captured by another unit. The use
     belongs to the unit of its definition, even through a named function. */
  mutable uses: Id.Map.t(Id.Set.t),
  mutable binders: Id.Map.t((TPat.t, TPat.t)),
};
type t = {
  book,
  unit_,
  inside: bool,
  whole: option(Id.t),
  instances: bool,
};

let empty = () => {
  roots: Id.Map.empty,
  literals: Id.Set.empty,
  heads: Id.Map.empty,
  facts: [],
};
let create = (~lexical=Id.Map.empty, ~postponed=Id.Set.empty, ()) => {
  book: {
    answers: Id.Map.empty,
    postponed,
    introductions: Id.Set.empty,
    waiting: Id.Map.empty,
    lexical,
    joined: Id.Map.empty,
    continued: Ctx.TyVarMap.empty,
    selected: Id.Map.empty,
    captured: [],
    neighbors: Id.Map.empty,
    labels: Id.Map.empty,
    replay: false,
    detached: false,
    active: false,
    named_holes: false,
    uses: Id.Map.empty,
    binders: Id.Map.empty,
  },
  unit_: empty(),
  inside: false,
  whole: None,
  instances: false,
};

/* A pattern or type checked in isolation has no enclosing program in
   which to install an answer. Coverage rechecking only reads labels. */
let detached = () => {
  let t = create();
  {
    ...t,
    book: {
      ...t.book,
      detached: true,
    },
  };
};
let replaying = t => t.book.replay;

let checkpoint = t => {
  let { roots, facts, literals, heads } = t.unit_;
  let answers = t.book.answers;
  let waiting = t.book.waiting;
  let postponed = t.book.postponed;
  let introductions = t.book.introductions;
  let active = t.book.active;
  let named_holes = t.book.named_holes;
  let binders = t.book.binders;
  let uses = t.book.uses;
  let joined = t.book.joined;
  let continued = t.book.continued;
  let selected = t.book.selected;
  let captured = t.book.captured;
  let neighbors = t.book.neighbors;
  let labels = t.book.labels;
  () => {
    t.unit_.roots = roots;
    t.unit_.facts = facts;
    t.unit_.literals = literals;
    t.unit_.heads = heads;
    t.book.answers = answers;
    t.book.waiting = waiting;
    t.book.postponed = postponed;
    t.book.introductions = introductions;
    t.book.active = active;
    t.book.named_holes = named_holes;
    t.book.binders = binders;
    t.book.uses = uses;
    t.book.joined = joined;
    t.book.continued = continued;
    t.book.selected = selected;
    t.book.captured = captured;
    t.book.neighbors = neighbors;
    t.book.labels = labels;
  };
};

let active = t => t.book.active;
let definition = (t, ~named, p, def) => {
  let e = Exp.strip_wrappers(def);
  /* A member of a local module belongs to the same enclosing
     function as a let at that position. */
  let own = !t.inside || named;
  let instances =
    switch (Pat.strip_wrappers(p).term, e.term) {
    | (Var(_), EmptyHole) => true
    /* Only a hole that supplies the entire unannotated definition. */
    | _ => false
    };
  {
    ...t,
    unit_: own ? empty() : t.unit_,
    whole: Some(Exp.rep_id(e)),
    instances,
  };
};
let body = t =>
  t.inside
    ? t
    : {
      ...t,
      inside: true,
    };

let root = (t, ctx, site, place) => {
  let id =
    switch ((place: Solver.place)) {
    | Argument(i) =>
      Id.derive(~salt="type-argument-" ++ Int.to_string(i), site)
    | Parameter
    | Written
    | Expression
    | Element => site
    };
  switch (Id.Map.find(t.book.answers, id)) {
  | Some(answer) => Solver.argument(answer)
  | None when t.book.detached => Typ.temp(Unknown(Internal))
  | None =>
    let instances = t.instances && Poly.equal(place, Solver.Expression);
    if (instances && !Id.Map.mem(t.book.uses, id)) {
      t.book.uses = Id.Map.set(t.book.uses, ~key=id, ~data=Id.Set.empty);
    };
    t.book.active = true;
    t.unit_.roots =
      Id.Map.set(
        t.unit_.roots,
        ~key=id,
        ~data={
          ctx,
          site,
          place,
          instances,
        },
      );
    Solver.variable(id);
  };
};

/* A solved hole can already have the entire polymorphic type.
   Suppress only a new introduction. A recursive poly and its body
   can be equal even though the original wrapper is still needed.
   wrap_exp gives each wrapper its own id derived from site and depth. */
let introduce = (t, ctx, ana, e: Exp.t, wrapped) =>
  switch (e.term) {
  | EmptyHole =>
    let id = Exp.rep_id(wrapped);
    if (Id.Set.mem(t.book.introductions, id)) {
      true;
    } else if (Option.exists(
                 Id.Map.find(t.book.answers, Exp.rep_id(e)), ~f=a =>
                 Typ.equal_up_to_aliases(ctx, Solver.argument(a), ana)
               )) {
      false;
    } else {
      t.book.introductions = Id.Set.add(t.book.introductions, id);
      true;
    };
  /* The rule applies unchanged to all other introduction forms. */
  | _ => true
  };

/* A projection alone says neither where a field is nor even
   whether its owner is a tuple or a module. */
let selects = (t, id, path) =>
  t.book.selected = Id.Map.add_multi(t.book.selected, ~key=id, ~data=path);

/* Unannotated parameters are solved like written holes. At a known expectation the parameter already has
   a type. Only the absence of both supplies a new variable. */
let parameter = (t, ctx, site, ana) =>
  Typ.is_syn(ana) ? root(t, ctx, site, Parameter) : ana;

/* An unlabeled ? in a tuple is also open at its label. Keep the
   label which the ordinary meet found, so a solution for the payload
   does not make the entry reject the label it already had. */
let remember_entries = (t, ctx, es, fields) =>
  if (t.book.active) {
    List.iter2_exn(es, fields, ~f=(e, field) =>
      switch (e, field) {
      | (Grammar.Unlabeled(u), Grammar.Labeled(eq, label, _)) =>
        switch (Typ.view(ctx, u)) {
        | Unknown(Infer(id, [])) =>
          let slot = Some((eq, label));
          let slot =
            switch (Id.Map.find(t.book.labels, id)) {
            | None => slot
            | Some(Some((_, old)))
                when
                  Option.equal(
                    String.equal,
                    Label.name(old),
                    Label.name(label),
                  ) => slot
            | Some(_) => None
            };
          t.book.labels = Id.Map.set(t.book.labels, ~key=id, ~data=slot);
        /* A label can only be installed at an open entry. */
        | _ => ()
        }
      /* A written label stays where it is. */
      | _ => ()
      }
    );
  };

let remember_labels = (t, ctx, met, ty) =>
  switch (Typ.view(ctx, ty), Typ.view(ctx, met)) {
  | (Prod(es), Prod(fields)) when List.length(es) == List.length(fields) =>
    remember_entries(t, ctx, es, fields)
  /* Only a product has entry labels. */
  | _ => ()
  };

let put_labels = (t, entries) =>
  List.map(
    entries,
    ~f=
      fun
      | Grammar.Unlabeled(u) as e =>
        switch (Id.Map.find(t.book.labels, Typ.rep_id(u))) {
        | Some(Some(_) as slot) => TupleEntry.with_slot(slot, u)
        | None
        | Some(None) => e
        }
      | Labeled(_) as e => e,
  );

/* A malformed type can contain an entire expression. The expression
   rule owns that subtree. Inspect only the type parts of this annotation,
   once per syntax object even if several probes ask about it. */
let written_hole = ty =>
  switch (Typ.written_term(ty)) {
  | Unknown(Hole(EmptyHole)) => !Id.equal(Typ.rep_id(ty), Id.invalid)
  /* This asks about the syntax of a question mark, not its meaning. */
  | _ => false
  };
let has_written_hole = {
  let in_parts = TypWalk.somewhere(written_hole);
  ty =>
    switch (Typ.written_term(ty)) {
    /* Neither spelling contains a question mark. A hole in a named
       definition was registered at the declaration, with its own id. */
    | Atom(_)
    | Var(_) => false
    /* Any other syntax is handled by the shared walk. */
    | _ => in_parts(ty)
    };
};

/* Keep ids and annotations on the user's type. Change only what the
   annotation denotes, after resolving names and erasing kind errors. */
let annotation = (~waiting=false, ~map=StaticsBase.Map.empty, t, ctx, ty) =>
  t.book.detached || !has_written_hole(ty)
    ? ty
    : Typ.map_term(
        ~f_typ=
          TypWalk.once((continue, ty) =>
            switch (Typ.written_term(ty)) {
            | _ when written_hole(ty) =>
              /* Under a poly or signature the binder is in scope here,
                 even when it is absent at the outer annotation. Declarations
                 are closed before the map exists, in their own context. */
              let site = Typ.rep_id(ty);
              let ctx =
                switch (StaticsBase.Map.lookup_typ(site, map)) {
                | Some(info) => info.ctx
                | None => ctx
                };
              /* The application checked its head before these slots.
                 Without a binder no evidence reaches them yet. Keep
                 their sites for this pass, leaving them free to learn
                 a type when e.g. a local let acquires a poly. */
              let answer =
                if (waiting) {
                  t.book.waiting =
                    Id.Map.set(
                      t.book.waiting,
                      ~key=site,
                      ~data={
                        ctx,
                        site,
                        place: Written,
                        instances: false,
                      },
                    );
                  ty;
                } else {
                  root(t, ctx, site, Written);
                };
              /* Keep the written ? and its identity where it stays open. */
              switch (Typ.view(ctx, answer)) {
              | Unknown(Internal) => ty
              /* A reference on the collection pass, or a solution. */
              | _ => answer
              };
            | Prod(es) when !Id.Map.is_empty(t.book.labels) =>
              continue(Typ.with_term(ty, Prod(put_labels(t, es))))
            /* Do not look for annotation holes in embedded expressions. */
            | Unknown(Hole(MultiHole(_))) when !has_written_hole(ty) => ty
            /* Only a written '?' is a root. */
            | _ => continue(ty)
            }
          ),
        ty,
      );

let declaration = (t, ctx, ty) => {
  let installed = annotation(t, ctx, ty);
  if (t.book.active && Typ.is_open(installed)) {
    t.book.named_holes = true;
  };
  installed;
};

/* A reference to A can lead to a hole inside the definition of A.
   Inspect aliases only in a program that has such a declaration. */
let open_in = (t, ctx, ty) =>
  t.book.named_holes
    ? StaticsBase.holds_of_definitions(ctx, ~holds=Typ.is_open, ty)
    : Typ.is_open(ty);

let fits = (~for_call=false, ~met=None, t, ctx, at, left, right) =>
  if (t.book.active && (open_in(t, ctx, left) || open_in(t, ctx, right))) {
    Option.iter(
      met,
      ~f=ty => {
        remember_labels(t, ctx, ty, left);
        remember_labels(t, ctx, ty, right);
      },
    );
    /* Store references in the graph, including those in a definition
       behind a name. For T = [?], a demand T on x has the same edge
       to the element as the demand [?]. Keep closed names as written. */
    let stored = ty =>
      t.book.named_holes
      && StaticsBase.holds_under_names(ctx, ~holds=Typ.is_open, ty)
        ? Typ.normalize(ctx, ty) : ty;
    t.unit_.facts = [
      {
        ctx,
        at,
        for_call,
        left: stored(left),
        right: stored(right),
      },
      ...t.unit_.facts,
    ];
  };

/* Use a term with an open part for the comparisons. For [1,x]
   the source of Int is 1, just as it is in [x,1]. A failed join has
   already recovered at the list or branch and contributes no fact. */
let join = (t, ctx, ids, tys) =>
  if (t.book.active) {
    switch (List.find(tys, ~f=open_in(t, ctx))) {
    | None => ()
    | Some(open_ty) =>
      List.iter2_exn(ids, tys, ~f=(id, ty) =>
        if (!phys_equal(open_ty, ty)) {
          fits(t, ctx, id, open_ty, ty);
        }
      )
    };
  };

/* A variable can supply labels but cannot acquire them. Ask the
   same question of a literal at a join and at an inferred argument. */
let may_label = e =>
  switch (LabeledTupleStaticsHelpers.literal_entries(Exp.strip_wrappers(e))) {
  | Some(es) =>
    TupleEntry.may_add_labels(
      Literal(TupleEntry.without_repeated_labels(es)),
    )
  | None => false
  };

/* A join can tell a written tuple its labels. Only these go back to
   the tuple rule. Payloads still come from checking the entries. */
let at_tuple = (t, ctx, e, ana) =>
  !t.book.replay
    ? ana
    : (
      switch (Id.Map.find(t.book.neighbors, Exp.rep_id(e))) {
      | Some(labels) when Typ.is_unknown(ctx, ana) => labels
      | Some(_)
      | None => ana
      }
    );

let by_neighbors = (~joining=?, ~empty, t, ctx, sites) => {
  open OptUtil.Syntax;
  let literal = (e: Info.exp) =>
    may_label(e.user_term)
    && Typ.is_unknown(e.typ_ctx, e.ana)
    && !
         Id.Map.mem(
           t.book.neighbors,
           Exp.rep_id(Exp.strip_wrappers(e.user_term)),
         );
  let typ = (e: Info.exp) => e.elab_syn_ty;
  let* aligned = Solver.align_literals(~joining?, ctx, ~literal, ~typ, sites);
  let+ met = Typ.meet_all(~joining?, ~empty, ctx, aligned);
  List.iter2_exn(sites, aligned, ~f=(e, ty) =>
    if (!phys_equal(typ(e), ty)) {
      let key = Exp.rep_id(Exp.strip_wrappers(e.user_term));
      if (!Id.Map.mem(t.book.neighbors, key)) {
        let data = TypWalk.map_parts(_ => Typ.temp(Unknown(SynSwitch)), ty);
        t.book.neighbors = Id.Map.set(t.book.neighbors, ~key, ~data);
      };
    }
  );
  (met, aligned);
};

/* As in #3804, ask neighbors only when the ordinary join failed.
   Collect demands from the same arrangement the tuple rule will see. */
let meet = (~joining=?, ~empty, t, ctx, sites, ids, tys) =>
  switch (Typ.meet_all(~joining?, ~empty, ctx, tys)) {
  | Some(_) as met =>
    join(t, ctx, ids, tys);
    met;
  | None when t.book.detached => None
  | None =>
    switch (by_neighbors(~joining?, ~empty, t, ctx, sites)) {
    | None => None
    | Some((met, aligned)) =>
      join(t, ctx, ids, aligned);
      Some(met);
    }
  };

/* Reuse the result of the ordinary module join, including the
   paths of all owners that the branches return together. */
let at_join = (t, branching, ty, known) => {
  if (t.book.active) {
    if (!Known.is_nothing(known)) {
      t.book.joined = Id.Map.set(t.book.joined, ~key=branching, ~data=known);
    };
    /* An inner vector can acquire further requirements in an
       enclosing branch. Consult the returned owners there, too. */
    List.iter(TypWalk.hidden_in(ty), ~f=(h: Grammar.hidden(_)) =>
      switch (h.thing) {
      | Vector(id, entries) when Id.equal(id, branching) =>
        List.iter(entries, ~f=entry =>
          switch (entry) {
          | Some(Vector(_) as inner) =>
            t.book.continued =
              Ctx.TyVarMap.update(
                t.book.continued, Thing.name(inner), ~f=parents =>
                [h.thing, ...Option.value(parents, ~default=[])]
              )
          | Some(One(_) | Some_hidden)
          | None => ()
          }
        )
      | One(_)
      | Vector(_)
      | Some_hidden => ()
      }
    );
  };
  known;
};

let branches = (~joining, t, ctx, sites, ids, tys) =>
  switch (
    meet(
      ~joining,
      ~empty=Typ.fresh(Unknown(Internal)),
      t,
      ctx,
      sites,
      ids,
      tys,
    )
  ) {
  | None => (
      SynTy.meet_of(Id, SynTy.unknown_internal()),
      [Mark.NoMeet(Id, Typ.add_source(ids, tys))],
    )
  | Some(ty) => (ty, [])
  };

/* The TypFun rule pairs binders by position. A solution at a hole
   in its expectation needs that correspondence in reverse. */
let under = (t, expected, actual) =>
  if (t.book.active) {
    List.iter2_exn(expected, actual, ~f=(written, local) =>
      t.book.binders =
        Id.Map.set(
          t.book.binders,
          ~key=TPat.rep_id(local),
          ~data=(local, written),
        )
    );
  };

/* Check both binding sites. A binder of the same spelling in an
   unrelated signature or function cannot make the type available. */
let at_binder = (binders, ctx, ty) => {
  let rename = x =>
    switch (TyVar.site(x)) {
    | Some(Binder(id)) =>
      Option.bind(Id.Map.find(binders, id), ~f=((local, written)) =>
        Option.bind(TPat.tyvar_of_utpat(written), ~f=name =>
          Option.some_if(
            Option.equal(
              Id.equal,
              Ctx.lookup_tvar_id(ctx, name),
              Some(TPat.rep_id(written)),
            ),
            (Typ.temp(Var(name)), local),
          )
        )
      )
    | None
    | Some(PathRoot(_) | Builtin) => None
    };
  let (args, locals) =
    List.unzip(List.filter_map(Typ.free_vars(ty), ~f=rename));
  Typ.subst_many(args, locals, ty);
};

/* At the boundary all captures are known. Until then, facts about
   fresh uses travel to the enclosing unit like any captured variable. */
let with_instances = (uses, roots) =>
  Id.Map.is_empty(uses)
    ? roots
    : Id.Map.fold(roots, ~init=roots, ~f=(~key, ~data, roots) =>
        switch (Id.Map.find(uses, key)) {
        | None => roots
        | Some(sites) =>
          List.fold(Id.Set.to_list(sites), ~init=roots, ~f=(acc, site) =>
            Id.Map.set(acc, ~key=site, ~data)
          )
        }
      );

/* At an inner solve, use the lexical type of a captured variable.
   Leave every variable owned here, including fresh instances, open
   for the usual comparison. The same facts in the other direction
   still carry the inner function's demands to the enclosing one. */
let lexical_facts = (lexical, roots, facts) =>
  if (Id.Map.is_empty(lexical) || Id.Map.is_empty(roots)) {
    List.rev(facts);
  } else {
    let outer =
      Id.Map.fold(roots, ~init=lexical, ~f=(~key, ~data as _, m) =>
        Id.Map.remove(m, key)
      );
    List.rev_map(facts, ~f=({ ctx, left, right, _ } as c: Solver.comparison) =>
      {
        ...c,
        left: Solver.fill(ctx, outer, left),
        right: Solver.fill(ctx, outer, right),
      }
    );
  };

let solve = (book, lexical, u) => {
  let roots = with_instances(book.uses, u.roots);
  Solver.solve(
    ~at_binder=at_binder(book.binders),
    ~literals=u.literals,
    ~joined=book.joined,
    ~continued=book.continued,
    ~selected=book.selected,
    roots,
    lexical_facts(lexical, roots, u.facts),
  );
};

let install = (prior, answers) =>
  Id.Map.merge_skewed(prior, answers, ~combine=(~key as _, _, fresh) =>
    fresh
  );

/* Units close inside out. Store the ones that still need information
   in the reverse order, so an intervening definition can first learn
   the type of its own captured variables and pass it to its children. */
let capture = ({ book, unit_, _ }) =>
  if (!book.replay
      && Id.Map.is_empty(book.lexical)
      && !Option.exists(List.hd(book.captured), ~f=phys_equal(unit_))) {
    book.captured = [unit_, ...book.captured];
  };

/* A root can belong to a parent unit. After closing this unit only the
   comparisons that still have a parent variable need to travel up. */
let close = (parent, t) => {
  let u = t.unit_;
  if (!phys_equal(parent.unit_, u)
      && (!Id.Map.is_empty(u.roots) || !List.is_empty(u.facts))) {
    let answers = solve(t.book, t.inside ? t.book.lexical : Id.Map.empty, u);
    /* A later non-call use can invalidate an application. Discard
       its comparisons as well as its inserted slots. */
    Id.Map.iteri(u.heads, ~f=(~key, ~data as head) =>
      if (Lazy.is_val(head)) {
        Option.iter(
          Lazy.force(head),
          ~f=predicted => {
            let a = Id.Map.find_exn(answers, key);
            let ctx = Id.Map.find_exn(u.roots, key).ctx;
            if (!Typ.equal_up_to_aliases(ctx, predicted, Solver.argument(a))) {
              t.book.postponed = Id.Set.add(t.book.postponed, key);
            };
          },
        );
      }
    );
    t.book.answers = install(t.book.answers, answers);
    let before = parent.unit_.facts;
    List.iter(u.facts, ~f=({ for_call, at, ctx, left, right }) =>
      fits(
        ~for_call,
        parent,
        ctx,
        at,
        Solver.fill(ctx, answers, left),
        Solver.fill(ctx, answers, right),
      )
    );
    if (t.inside
        && !Id.Map.is_empty(u.roots)
        && !phys_equal(before, parent.unit_.facts)) {
      capture(t);
    };
  };
};
/* OPEN G. This is where a definition would quantify its remaining free
   variables (#3733). Keep existing polymorphic definitions as they are. */
let export_type = (parent, t, ctx, ty) =>
  if (phys_equal(parent.unit_, t.unit_)) {
    ty;
  } else {
    let ty =
      Id.Map.is_empty(t.unit_.roots)
        ? ty : Solver.fill(ctx, t.book.answers, ty);
    if (t.inside && t.book.active && Typ.is_open(ty)) {
      capture(t);
      Solver.runtime(Solver.fill(ctx, t.book.lexical, ty));
    } else {
      ty;
    };
  };

/* Only arguments introduced by the head of this very call are
   fresh here. An application can have several groups of slots. */
let rec local_argument = (fn, { site, place, _ } as root: Solver.root) => {
  let head = Exp.strip_wrappers(fn);
  switch (place, head.term) {
  | (Argument(_), _) => Id.equal(site, Exp.rep_id(head))
  | (Written, TypAp(e, args)) =>
    List.exists(TypDeferral.slots(args), ~f=ty =>
      Id.equal(site, Typ.rep_id(Typ.strip_wrappers(ty)))
    )
    || local_argument(e, root)
  /* The other sites can be shared by several uses. */
  | _ => false
  };
};

/* A closed argument may already supply a polymorphic head for
   the next application, possibly through a local name. Store that
   head for calls only. Keep the link to the result in the original
   type so that other demands can still disagree with it. */
let result_head = (t, ctx, fn, input, arg: Info.exp, result) =>
  switch (Typ.view(ctx, result)) {
  | Unknown(Infer(id, [])) =>
    switch (Id.Map.find(t.unit_.roots, id)) {
    | Some(root)
        when
          local_argument(fn, root)
          && !Id.Set.mem(t.book.postponed, id)
          && !open_in(t, ctx, arg.elab_syn_ty) =>
      let input_type =
        lazy({
          let unit_ = {
            ...empty(),
            roots: Id.Map.singleton(id, root),
            literals: t.unit_.literals,
          };
          fits(
            {
              ...t,
              unit_,
            },
            ctx,
            Exp.rep_id(arg.user_term),
            input,
            arg.elab_syn_ty,
          );
          let answers = solve(t.book, Id.Map.empty, unit_);
          let ty = Solver.argument(Id.Map.find_exn(answers, id));
          switch (Typ.view(ctx, ty)) {
          | Poly(_) => Some(ty)
          /* The next application only needs to know about polymorphism. */
          | _ => None
          };
        });
      t.unit_.heads = Id.Map.set(t.unit_.heads, ~key=id, ~data=input_type);
    /* A slot from elsewhere might have received other arguments. */
    | _ => ()
    }
  /* Every other result already has its head or needs a solve. */
  | _ => ()
  };

let callable = (t, ctx, ty) =>
  Id.Map.is_empty(t.unit_.heads)
    ? ty
    : (
      switch (Typ.view(ctx, ty)) {
      | Unknown(Infer(id, [])) =>
        Option.bind(Id.Map.find(t.unit_.heads, id), ~f=Lazy.force)
        |> Option.value(~default=ty)
      /* Only a fresh result variable can have a saved application head. */
      | _ => ty
      }
    );

/* For a fresh implicit instance, keep exactly the prefix of binders
   needed for its expected type. This is the head rule of #3804. */
let implicit = (t, ctx, e, ~applied, ~constructor, ~ana, ~syn, ~mismatch) => {
  switch (Typ.view(ctx, syn)) {
  /* Only a universal type can supply arguments. A nested constructor
     already asks for an instance without an application or mismatch. */
  | Poly(_, body)
      when
        applied
        || mismatch
        || !
             Option.exists(
               t.whole,
               ~f=Id.equal(Exp.rep_id(Exp.strip_wrappers(e))),
             )
        && (
          switch (e.term) {
          /* Rechecking an elaborated constructor on its own must recover
             the schema under its type application. Only written uses
             can ask for a new instance without an application. */
          | Constructor(_, Some(Some(_))) => false
          /* A written constructor or a value of a polymorphic sum. */
          | _ =>
            constructor
            || Option.is_some(Typ.get_sum_constructors(ctx, body))
          }
        ) =>
    let site = Exp.rep_id(e);
    let is_poly = ty =>
      switch (Typ.view(ctx, ty)) {
      | Poly(_) => true
      /* Only a poly takes type arguments. */
      | _ => false
      };
    let remaining = is_poly(ana);
    /* If a polymorphic expectation cannot be reached by removing a
       prefix, none of the speculative applications is in the program. */
    let discard = remaining ? checkpoint(t) : Fn.id;
    let stop = (_, ty) => remaining && Typ.is_consistent(ctx, ana, ty);
    let (groups, ty) =
      MatchedTyp.instantiate_polys(ctx, syn, ~stop, ~args_of=(i, binders) =>
        List.mapi(binders, ~f=(j, _) => root(t, ctx, site, Argument(i + j)))
      );
    if (List.is_empty(groups) || remaining && !is_poly(ty)) {
      discard();
      None;
    } else {
      Some((groups, ty));
    };
  /* Either monomorphic or passed as a polymorphic value. */
  | _ => None
  };
};
/* Freshen only a use of a bare missing definition. A written
   annotation and a hole under an application are shared as usual. */
let instance = (t, ctx, e: Exp.t, ty) =>
  switch (e.term) {
  | Var(_)
  | Dot(_) when t.book.active || t.book.replay =>
    let site = Exp.rep_id(e);
    switch (Id.Map.find(t.book.answers, site)) {
    | Some({ place: Expression, _ } as a) => Some(Solver.argument(a))
    | Some(_)
    | None =>
      switch (Typ.view(ctx, ty)) {
      | Unknown(Infer(id, [])) =>
        switch (Id.Map.find(t.book.uses, id)) {
        | Some(sites) =>
          t.book.uses =
            Id.Map.set(t.book.uses, ~key=id, ~data=Id.Set.add(sites, site));
          Some(Solver.variable(site));
        | None => None
        }
      /* Only a whole missing definition has this reference. */
      | _ => None
      }
    };
  /* Only a named variable or selected member can use such a definition. */
  | _ => None
  };
let instantiate = (t, ctx, e, ~applied, ~constructor, ~ana, ~syn, ~mismatch) => {
  /* Even an already labeled literal can be arranged in the order
     of a known expectation. Solver.at_literal checks its claims. */
  if (t.book.active
      && Option.is_some(
           LabeledTupleStaticsHelpers.literal_entries(Exp.strip_wrappers(e)),
         )) {
    t.unit_.literals = Id.Set.add(t.unit_.literals, Exp.rep_id(e));
  };
  let syn = applied ? callable(t, ctx, syn) : syn;
  implicit(t, ctx, e, ~applied, ~constructor, ~ana, ~syn, ~mismatch);
};
/* The outermost application has the id of the expression, so that a probe there
   sees the instance. What is inserted has an implicit id at its type arguments,
   which substitution goes under and does not replace, as it does a variable
   that they are applied to (ImplicitQuantification.is_implicit_typap). A
   constructor is given its own by this, too. */
let apply = (~user_term: Exp.t, ~casts, e: Exp.t, groups) => {
  let site = Exp.rep_id(user_term);
  let count = List.length(groups);
  let inner = i =>
    IdTagged.mk_internal([
      Id.derive_implicit(~salt="instance-" ++ Int.to_string(i), site),
    ]);
  /* The casts of this rule produce the poly. Applying them around
     the instance instead would give the monomorphic result its
     old type, e.g. for a hole that acquired a polymorphic sum. */
  let value = inner(0, e.term);
  List.foldi(
    groups,
    ~init=StaticsBase.with_casts(value, casts(value)),
    ~f=(i, fn, args) => {
      let args: Typ.t =
        Grammar.typ(
          IdTagged.mk_internal(
            [
              Id.derive_implicit(
                ~salt="type-arguments-" ++ Int.to_string(i),
                site,
              ),
            ],
            TypTuple(args): Typ.term,
          ),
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

let answers = (m: StaticsBase.Map.t, site) =>
  switch (Id.Map.find(m, site)) {
  | Some(InfoExp({ inferred, _ }))
  | Some(InfoTyp({ inferred, _ }))
  | Some(InfoPat({ inferred, _ })) => inferred
  /* No other sort originates a type variable. */
  | Some(_)
  | None => []
  };

let publish = (m: StaticsBase.Map.t, ~key, ~data as answer: Solver.answer) =>
  /* The instantiations of a missing definition contribute to its answer. */
  Solver.equal_place(answer.place, Expression) && !Id.equal(key, answer.site)
    ? m
    : {
      let { site, place, conflict, _ }: Solver.answer = answer;
      let index = (a: Solver.answer) =>
        switch (a.place) {
        | Argument(i) => i
        | Expression
        | Element
        | Parameter
        | Written => (-1)
        };
      let inferred =
        List.sort([answer, ...answers(m, site)], ~compare=(x, y) =>
          Int.compare(index(x), index(y))
        );
      let mark = marks =>
        switch (conflict) {
        | None => marks
        | Some(reason) => [Mark.InferenceConflict(place, reason), ...marks]
        };
      switch (Id.Map.find(m, site)) {
      | Some(InfoExp(i)) =>
        StaticsBase.Map.add_info(
          Exp.info_ids(i.user_term),
          InfoExp({
            ...i,
            inferred,
            marks: mark(i.marks),
          }),
          m,
        )
      | Some(InfoPat(i)) =>
        StaticsBase.Map.add_info(
          Pat.info_ids(i.user_term),
          InfoPat({
            ...i,
            inferred,
            marks: mark(i.marks),
          }),
          m,
        )
      | Some(InfoTyp(i)) =>
        let installed = Solver.argument(answer);
        StaticsBase.Map.add_info(
          Typ.info_ids(i.user_term),
          InfoTyp({
            ...i,
            inferred,
            marks: mark(i.marks),
            ty:
              switch (Typ.view(i.ctx, installed)) {
              | Unknown(Internal)
              | Unknown(Infer(_)) => i.ty
              /* A concrete answer, including an explicit dynamic type. */
              | _ => installed
              },
          }),
          m,
        );
      /* Only-type probes do not build a complete map. */
      | Some(_)
      | None => m
      };
    };

/* Fill lexical inputs outside in, using the collected comparisons.
   An enclosing solve can settle x in time for the next one to infer
   y in [x,y], and that solution can reach a still deeper function. */
let lexical_context = book =>
  List.fold(book.captured, ~init=book.answers, ~f=(lexical, u) =>
    Id.Map.is_empty(u.roots)
      ? lexical : install(lexical, solve(book, lexical, u))
  );

/* A solved result can expose another polymorphic head. A disproved
   prediction permanently postpones that site to the ordinary solve.
   Between such restarts, after the one lexical recollection, each
   replay must install a new answer or a label request. The keys are
   sites of the program, with the finite prefix of binders instantiated
   there. MatchedTyp.instantiate_polys
   stops at a recursive binder. Checkpoints undo speculative keys. */
let run = (parent, walk) =>
  switch (parent) {
  | Some(t) => walk(t)
  | None =>
    let rec pass = t => {
      let book = t.book;
      book.active = false;
      book.waiting = Id.Map.empty;
      let postponed = book.postponed;
      let neighbors = book.neighbors;
      let before = book.answers;
      let current = {
        ...t,
        unit_: empty(),
      };
      let result = walk(current);
      close(t, current);
      if (!phys_equal(postponed, book.postponed)) {
        pass(create(~postponed=book.postponed, ()));
      } else if (Id.Map.length(before) == Id.Map.length(book.answers)
                 && Id.Map.length(neighbors) == Id.Map.length(book.neighbors)) {
        /* A slot that still has no binder is unconstrained. Publish
           the same open answer as for any other unused variable. */
        if (!Id.Map.is_empty(book.waiting)) {
          let pending = {
            ...empty(),
            roots: book.waiting,
          };
          let answers = solve(book, Id.Map.empty, pending);
          book.answers = install(answers, book.answers);
        };
        (book, result);
      } else if (!book.replay
                 && !List.is_empty(book.captured)
                 && !Id.Map.is_empty(book.answers)) {
        /* The first collection closed a named function before its
           lexical inputs were available. Its clients may now learn a
           different type, so collect once with those inputs in place. */
        pass(
          create(~lexical=lexical_context(book), ~postponed, ()),
        );
      } else {
        book.replay = true;
        pass(t);
      };
    };
    let (book, (info: Info.exp, elab, m)) = pass(create());
    if (Id.Map.is_empty(book.answers)) {
      (info, elab, m);
    } else {
      let m =
        Id.Map.fold(book.answers, ~init=m, ~f=(~key, ~data, m) =>
          publish(m, ~key, ~data)
        );
      /* A lifted literal can have a different type at the cursor. Keep
         the type returned by the rule to the enclosing expression. */
      let id = Exp.rep_id(info.user_term);
      let info =
        switch (answers(m, id)) {
        | [] => info
        | inferred => {
            ...info,
            inferred,
            marks:
              (StaticsBase.Map.lookup_exp(id, m) |> Option.value_exn).marks,
          }
        };
      (info, elab, m);
    };
  };
