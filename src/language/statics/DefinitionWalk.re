open Util;
open StaticsBase;

/* `let p = def`, analyzed before the scope it binds over: see
   [uexp_to_info_map]'s `let_binding`. */
type let_binding = {
  p: Pat.t,
  def: Info.exp,
  def_elab: Exp.t,
  ty_p: Typ.t,
  ctx_scope: Ctx.t,
  modules: Ctx.TyVarMap.t(Known.t),
  /* Names needed to bind the pattern at another type during a dispute. */
  declared: list(string),
  is_rec: bool,
  /* What the enclosing signature checked on this binding. */
  checked_at: option(Typ.t),
  /* The signature's expectations that apply only at the binders. */
  at_binder: list((string, Typ.t)),
  /* The type the pattern is ascribed, its open parts the definition's as it is
     written: one with an error has the type expected of it otherwise. */
  own_ty: Typ.t,
};

/* A binding completed once its scope is analyzed: see `let_finish`. */
type let_finished = {
  p_ana: Info.pat,
  p_elab: Pat.t,
  def_elab: Exp.t,
  marks: list(Mark.t),
  co_ctx: CoCtx.t,
  probe_targets: SubexpProbeTargets.t,
};

/* `type T = def`, analyzed before the scope it binds over: see
   [type_decl_to_info_map]. */
type type_declared = {
  /* The declaration, unless its head names no alias. */
  bound: option(TypeDecl.t),
  ctx_scope: Ctx.t, /* binds the alias and its constructors */
  def_info: Info.typ,
  co_ctx: CoCtx.t,
};

/* A partial application must keep the constructor's own cast until
   its remaining arguments arrive (ascribe_constructor). */
type application =
  | BeforeDot
  | Unapplied
  | TypeArgument(Typ.t)
  | Direct(Typ.t)
  | Deferred(Typ.t);

/* Inputs to the ordinary rules, after desugaring and signature lookup.
   The incoming scope and probes are checked separately. */
type binding = {
  p: Pat.t,
  user_pat: Pat.t,
  def: Exp.t,
  expectation: option(ModuleHelpers.pat_expectation),
  guide: option(Typ.t),
  at_binder: list((string, Typ.t)),
};
type statement = {
  term: Exp.t,
  result: bool,
  ana: Typ.t,
  guide: option(Typ.t),
  ap_head: application,
  chain: ImplicitQuantification.chain,
  own_tvars: list(ImplicitQuantification.variable),
};
type mode = {
  scope: ImplicitQuantification.scope,
  ana_written: bool,
  is_in_filter: bool,
};
type down('s, 'a) = {
  source: 's,
  mode,
  ctx: Ctx.t,
  ancestors: Info.ancestors,
  binding: 'a,
  infos: Map.t,
};
type saved = {
  down: down(binding, let_binding),
  finished_at: Typ.t,
  uses: CoCtx.t,
  finished: let_finished,
  local: Map.t,
};
/* A fragment belongs to the binder, type declaration or statement at
   definition. None covers enclosing syntax, extra shard ids and the
   ordinary suffix after a changed scope. Remove every before first,
   then install every after. A site can move between fragments. */
type change = {
  definition: option(Id.t),
  before: Map.t,
  after: Map.t,
};
type cache = {
  surrounding: Map.t,
  other: Id.Map.t(Map.t),
  containers: Id.Map.t((Ctx.t, Ctx.t)),
  bindings: Id.Map.t(saved),
  statements: Id.Map.t(down(statement, (Info.exp, Exp.t))),
  declarations: Id.Map.t(down((TPat.t, Typ.t), type_declared)),
  merged: Map.t,
  probes: Id.Map.t(unit),
};
type pass = {
  previous: cache,
  mutable containers: Id.Map.t((Ctx.t, Ctx.t)),
  mutable local_size: int,
  probe_changes: Id.Map.t(unit),
  mutable bindings: Id.Map.t(saved),
  visited: ObjectTable.t(saved, unit),
  mutable remaining: int,
  mutable changes: list(change),
  mutable completed: list((Id.t, saved)),
  mutable stopped: bool,
  mutable statements: Id.Map.t(down(statement, (Info.exp, Exp.t))),
  mutable declarations: Id.Map.t(down((TPat.t, Typ.t), type_declared)),
  parents: ObjectTable.t(Info.ancestors, (Info.ancestors, bool)),
};

let active = pass =>
  switch (pass) {
  | Some({ stopped: true, _ }) => None
  | Some({ stopped: false, _ }) as p => p
  | None => None
  };

/* Consecutive items share the whole ancestor list but its head. */
let same_parents = (pass, old, now) => {
  let rec same = (a, b) =>
    phys_equal(a, b)
    || (
      switch (ObjectTable.find(pass.parents, a)) {
      | Some((prior, equal)) when phys_equal(prior, b) => equal
      | None
      | Some(_) =>
        switch (a, b) {
        | ([x, ...xs], [y, ...ys]) => Id.equal(x, y) && same(xs, ys)
        | ([], _)
        | (_, []) => false
        }
      }
    );
  let equal = same(old, now);
  if (!List.is_empty(old)) {
    ObjectTable.set(pass.parents, old, (now, equal));
  };
  equal;
};

/* Replace only the path above this item. A node with no such tail
   belongs to another walk, so fall back to the ordinary analysis. */
let replace_parents = (~from, ~onto) => {
  let rec go = path =>
    if (phys_equal(path, from)) {
      Some(onto);
    } else {
      switch (path) {
      | [] => None
      | [x, ...xs] => Option.map(go(xs), ~f=xs => [x, ...xs])
      };
    };
  go;
};

let merge_infos = (a, b) =>
  Id.Map.merge_skewed(a, b, ~combine=(~key as _, _, later) => later);

/* Independent fragments must be disjoint. With a duplicate site
   preserve the ordinary order of writes by repeating the whole check. */
exception Overlap;
let join = (a, b) => {
  let m = merge_infos(a, b);
  if (Id.Map.length(m) != Id.Map.length(a) + Id.Map.length(b)) {
    raise(Overlap);
  };
  m;
};

/* Start from the previous two maps. A replacement is already known
   when the binding finishes. Only if a definition disappeared do we
   have to look for it. Retire ids before inserting any (an id may have
   moved into a different definition). */
let assemble = (pass, rest) => {
  if (pass.remaining != 0) {
    Id.Map.iteri(pass.previous.bindings, ~f=(~key, ~data) =>
      if (Option.is_none(ObjectTable.find(pass.visited, data))) {
        if (!pass.stopped) {
          pass.bindings = Id.Map.remove(pass.bindings, key);
        };
        pass.changes = [
          {
            definition: Some(key),
            before: data.local,
            after: Map.empty,
          },
          ...pass.changes,
        ];
      }
    );
  };
  let merged =
    if (pass.stopped) {
      /* Rebuild only the retained prefix. No walk over discarded sites. */
      pass.bindings = Id.Map.empty;
      List.fold(
        pass.completed,
        ~init=Map.empty,
        ~f=(m, (key, saved)) => {
          pass.bindings = Id.Map.set(pass.bindings, ~key, ~data=saved);
          merge_infos(m, saved.local);
        },
      );
    } else {
      let merged =
        List.fold(pass.changes, ~init=pass.previous.merged, ~f=(m, edit) =>
          Id.Map.fold(edit.before, ~init=m, ~f=(~key, ~data as _, m) =>
            Id.Map.mem(edit.after, key) ? m : Id.Map.remove(m, key)
          )
        );
      List.fold(pass.changes, ~init=merged, ~f=(m, edit) =>
        merge_infos(m, edit.after)
      );
    };
  (merged, join(merged, rest));
};

type reuse =
  | Fresh
  | Unchanged
  | Moved(Map.t => option(Map.t));

/* A probe only enters the witness of the expression or pattern at
   its own id. Enclosing rules combine the witnesses again on return. */
let probes_unchanged = (pass, infos) =>
  Id.Map.is_empty(pass.probe_changes)
  || {
    let disjoint = (small, large) =>
      Id.Map.for_alli(small, ~f=(~key, ~data as _) =>
        !Id.Map.mem(large, key)
      );
    Id.Map.length(infos) < Id.Map.length(pass.probe_changes)
      ? disjoint(infos, pass.probe_changes)
      : disjoint(pass.probe_changes, infos);
  };

let same_expectation =
  Option.equal(
    (a: ModuleHelpers.pat_expectation, b: ModuleHelpers.pat_expectation) =>
    List.equal(String.equal, a.names, b.names)
    && FloatLitBits.same_type(a.ty, b.ty)
  );
let same_guide = Option.equal(FloatLitBits.same_type);
let same_binding = (a: binding, b: binding) =>
  FloatLitBits.same_exp(a.def, b.def)
  /* SugaredLet.desugar takes p directly from the written pattern. */
  && FloatLitBits.same_pat(a.user_pat, b.user_pat)
  && same_expectation(a.expectation, b.expectation)
  && same_guide(a.guide, b.guide)
  && List.equal(
       ((x, t), (y, u)) =>
         String.equal(x, y) && FloatLitBits.same_type(t, u),
       a.at_binder,
       b.at_binder,
     );
let same_application = (a, b) =>
  switch (a, b) {
  | (BeforeDot, BeforeDot)
  | (Unapplied, Unapplied) => true
  | (Direct(t), Direct(u))
  | (Deferred(t), Deferred(u))
  | (TypeArgument(t), TypeArgument(u)) => FloatLitBits.same_type(t, u)
  | (BeforeDot | Unapplied | Direct(_) | Deferred(_) | TypeArgument(_), _) =>
    false
  };
let same_statement = (a: statement, b: statement) =>
  FloatLitBits.same_exp(a.term, b.term)
  && Bool.equal(a.result, b.result)
  && FloatLitBits.same_type(a.ana, b.ana)
  && same_guide(a.guide, b.guide)
  && same_application(a.ap_head, b.ap_head)
  && Poly.equal(a.chain, b.chain)
  && Poly.equal(a.own_tvars, b.own_tvars);

let same_mode = (a, b) =>
  Bool.equal(a.ana_written, b.ana_written)
  && Bool.equal(a.is_in_filter, b.is_in_filter)
  && ImplicitQuantification.same_scope(a.scope, b.scope);

let reuse = (~pass, ~ctx, ~mode, ~ancestors, ~equal, ~move, source, old) => {
  open OptUtil.Syntax;
  let* d = old;
  if (!Ctx.shared(ctx, d.ctx)
      || !same_mode(mode, d.mode)
      || !equal(source, d.source)
      || !probes_unchanged(pass, d.infos)) {
    None;
  } else if (same_parents(pass, d.ancestors, ancestors)) {
    Some((d, Unchanged));
  } else {
    /* Same scope, different location. No lazy computation changes its
       input context. A path without this tail rules the hit out. */
    let parents = replace_parents(~from=d.ancestors, ~onto=ancestors);
    let relocate = Map.map_ctx(~parents, Option.some, Map.empty);
    let* infos = relocate(d.infos);
    let+ binding = move(~parents, d.binding);
    (
      {
        ...d,
        ancestors,
        binding,
        infos,
      },
      Moved(relocate),
    );
  };
};

/* Only an identical extension of the very same input can be shared.
   A different extension cannot occur in the tail of any saved scope.
   Pass no cache to the remaining rules, including nested literals. */
let share = (~pass, ~ctx, prior, scope: Ctx.t) =>
  switch (prior) {
  | Some((before, after))
      when
        Ctx.shared(ctx, before)
        && List.equal(
             FloatLitBits.same_entry,
             Ctx.added_bindings(scope, ctx).entries,
             Ctx.added_bindings(after, before).entries,
           ) => after
  | None
  | Some(_) =>
    if (scope.size > ctx.size
        && (
          !Id.Map.is_empty(pass.previous.bindings)
          || !Id.Map.is_empty(pass.previous.declarations)
        )) {
      pass.stopped = true;
    };
    scope;
  };

/* A literal delegates its analysis to members. Its exports, including
   the outer binding site, are still an extension that can be shared. */
let container = (~pass, ~ctx, p, b: let_binding) =>
  if (pass.stopped) {
    b;
  } else {
    let key = Pat.rep_id(p);
    let prior = Id.Map.find(pass.previous.containers, key);
    let ctx_scope = share(~pass, ~ctx, prior, b.ctx_scope);
    pass.containers =
      Id.Map.set(pass.containers, ~key, ~data=(ctx, ctx_scope));
    {
      ...b,
      ctx_scope,
    };
  };

let analyze =
    (~pass, ~ctx, ~mode, ~ancestors, ~equal, ~move, source, old, compute) =>
  switch (reuse(~pass, ~ctx, ~mode, ~ancestors, ~equal, ~move, source, old)) {
  | Some(hit) => hit
  | None =>
    let (binding, infos) = compute(Map.empty);
    (
      {
        source,
        mode,
        ctx,
        ancestors,
        binding,
        infos,
      },
      Fresh,
    );
  };

let move_binding = (~parents, b: let_binding) => {
  open OptUtil.Syntax;
  let+ def = Info.map_exp_ctx(~parents, Option.some, b.def);
  {
    ...b,
    def,
  };
};

let move_finish = (s, down, relocate) => {
  open OptUtil.Syntax;
  let parents = replace_parents(~from=s.down.ancestors, ~onto=down.ancestors);
  let* p_ana = Info.map_pat_ctx(~parents, Option.some, s.finished.p_ana);
  let+ local = relocate(s.local);
  {
    ...s,
    down,
    local,
    finished: {
      ...s.finished,
      p_ana,
    },
  };
};

/* A module first returns its members, then the binding of the module,
   then the enclosing expression. A continuation can therefore change the
   type of the answer. Keep those frames on the same stack as let finishes. */
type walk('a) =
  | Done('a)
  | Next(unit => walk('a), 'a => 'a)
  | Bind(walk('b), 'b => walk('a)): walk('a);

let bind = (step, f) =>
  switch (step) {
  | Done(r) => f(r)
  | Next(_)
  | Bind(_) => Bind(step, f)
  };

let after_step = (step, f) =>
  switch (step) {
  | Done(r) => Done(f(r))
  | Next(next, finish) => Next(next, r => f(finish(r)))
  | Bind(_) => bind(step, r => Done(f(r)))
  };

type stack('a, 'b) =
  | Empty: stack('a, 'a)
  | Finish('a => 'a, stack('a, 'b))
  | Continue('a => walk('c), stack('c, 'b)): stack('a, 'b);

type progress('a) =
  | Complete('a)
  | More(unit => progress('a));

let rec drive: type a b. (walk(a), stack(a, b)) => progress(b) =
        (step, pending) =>
  switch (step) {
  | Bind(inner, k) => drive(inner, Continue(k, pending))
  | Next(next, finish) =>
    More(() => drive(next(), Finish(finish, pending)))
  | Done(value) =>
    switch (pending) {
    | Empty => Complete(value)
    | Continue(k, rest) => drive(k(value), rest)
    | Finish(f, rest) => More(() => drive(Done(f(value)), rest))
    }
  };

let begin_walk = step => drive(step, Empty);
let rec drain =
  fun
  | Complete(value) => value
  | More(next) => drain(next());
let run =
  fun
  | Done(value) => value
  | step => drain(begin_walk(step));

let statement =
    (~pass, ~ctx, ~mode, ~ancestors, source: statement, m, compute) => {
  let key = Exp.rep_id(source.term);
  let move = (~parents, (info, elab)) => {
    open OptUtil.Syntax;
    let+ info = Info.map_exp_ctx(~parents, Option.some, info);
    (info, elab);
  };
  let (down, _) =
    analyze(
      ~pass,
      ~ctx,
      ~mode,
      ~ancestors,
      ~equal=same_statement,
      ~move,
      source,
      Id.Map.find(pass.previous.statements, key),
      m => {
        let (i, e, m) = compute(m);
        ((i, e), m);
      },
    );
  pass.statements = Id.Map.set(pass.statements, ~key, ~data=down);
  let (i, e) = down.binding;
  (i, e, join(m, down.infos));
};

let declaration = (~pass, ~ctx, ~mode, ~ancestors, (p, t), m, compute) => {
  let key = TPat.rep_id(p);
  let old = Id.Map.find(pass.previous.declarations, key);
  let move = (~parents, d: type_declared) => {
    open OptUtil.Syntax;
    let+ ancestors = parents(d.def_info.ancestors);
    {
      ...d,
      def_info: {
        ...d.def_info,
        ancestors,
      },
    };
  };
  let equal = ((p, t), (q, u)) =>
    FloatLitBits.same_tpat(p, q) && FloatLitBits.same_type(t, u);
  let (down, _) =
    analyze(
      ~pass,
      ~ctx,
      ~mode,
      ~ancestors,
      ~equal,
      ~move,
      (p, t),
      old,
      m => {
        let (d: type_declared, m) = compute(m);
        let prior = Option.map(old, ~f=o => (o.ctx, o.binding.ctx_scope));
        (
          {
            ...d,
            ctx_scope: share(~pass, ~ctx, prior, d.ctx_scope),
          },
          m,
        );
      },
    );
  pass.declarations = Id.Map.set(pass.declarations, ~key, ~data=down);
  (down.binding, join(m, down.infos));
};

/* Descent only gives the scope of the rest. Returning checks the
   pattern's real uses, warnings and fixpoint, even after a descent hit. */
let prepare =
    (~pass, ~ctx, ~mode, ~ancestors, source: binding, m, compute, finish) => {
  let key = Pat.rep_id(source.p);
  let old = Id.Map.find(pass.previous.bindings, key);
  let (down, kept) =
    analyze(
      ~pass,
      ~ctx,
      ~mode,
      ~ancestors,
      ~equal=same_binding,
      ~move=move_binding,
      source,
      Option.map(old, ~f=s => s.down),
      m => {
        let (b: let_binding, m) = compute(m);
        let prior =
          Option.map(old, ~f=s => (s.down.ctx, s.down.binding.ctx_scope));
        (
          {
            ...b,
            ctx_scope: share(~pass, ~ctx, prior, b.ctx_scope),
          },
          m,
        );
      },
    );
  let complete = (binding: let_binding, uses, m) => {
    /* Statics may have chosen the signature spelling at the binder.
       That choice depends on siblings outside the saved definition. */
    let finished_at = binding.ty_p;
    let prior =
      switch (old, kept) {
      | (Some(s), Unchanged | Moved(_))
          when
            phys_equal(finished_at, s.finished_at)
            && probes_unchanged(pass, s.local)
            && CoCtx.equal(s.uses, uses) =>
        switch (kept) {
        | Unchanged => Some(s)
        | Moved(move) => move_finish(s, down, move)
        | Fresh => None
        }
      | (None, Fresh | Unchanged | Moved(_))
      | (Some(_), Fresh | Unchanged | Moved(_)) => None
      };
    let saved =
      Option.value_or_thunk(
        prior,
        ~default=() => {
          let (finished, local) = finish(binding, uses, down.infos);
          {
            down,
            finished_at,
            uses,
            finished,
            local,
          };
        },
      );
    pass.local_size = pass.local_size + Id.Map.length(saved.local);
    pass.completed = [(key, saved), ...pass.completed];
    let kept =
      switch (old) {
      | Some(s) when Option.is_none(ObjectTable.find(pass.visited, s)) =>
        ObjectTable.set(pass.visited, s, ());
        pass.remaining = pass.remaining - 1;
        phys_equal(s, saved);
      | None
      | Some(_) => false
      };
    if (!kept) {
      let before = Option.value_map(old, ~default=Map.empty, ~f=s => s.local);
      pass.changes = [
        {
          definition: Some(key),
          before,
          after: saved.local,
        },
        ...pass.changes,
      ];
      pass.bindings = Id.Map.set(pass.bindings, ~key, ~data=saved);
    };
    (saved.finished, m);
  };
  (down.binding, m, complete);
};

let empty = (~surrounding=Map.empty, probe_ids) => {
  surrounding,
  other: Id.Map.empty,
  bindings: Id.Map.empty,
  statements: Id.Map.empty,
  declarations: Id.Map.empty,
  containers: Id.Map.empty,
  merged: Map.empty,
  probes: probe_ids,
};
let start = (~previous, ~probe_ids) => {
  let previous =
    switch (previous) {
    | Some(c) => c
    | None => empty(probe_ids)
    };
  /* Index additions and removals once. Switching Auto Probe to All
     can change a site in every definition. */
  let probe_changes =
    if (Id.Map.equal(Unit.equal, previous.probes, probe_ids)) {
      Id.Map.empty;
    } else {
      Id.Map.merge(previous.probes, probe_ids, ~f=(~key as _, change) =>
        switch (change) {
        | `Left ()
        | `Right () => Some()
        | `Both(_) => None
        }
      );
    };
  let pass = {
    previous,
    containers: Id.Map.empty,
    local_size: 0,
    probe_changes,
    bindings: previous.bindings,
    visited: ObjectTable.create(),
    remaining: Id.Map.length(previous.bindings),
    changes: [],
    stopped: false,
    completed: [],
    statements: Id.Map.empty,
    declarations: Id.Map.empty,
    parents: ObjectTable.create(),
  };
  pass;
};

/* Statements and type declarations, unlike let fragments, are present
   during the enclosing rule. Keep its final writes at those sites. */
let separate = (units, (rest, other)) =>
  Id.Map.fold(
    units,
    ~init=(rest, other),
    ~f=(~key, ~data, (rest, other)) => {
      let (rest, infos) =
        Id.Map.fold(
          data.infos,
          ~init=(rest, data.infos),
          ~f=(~key, ~data, (rest, infos)) => {
            let actual =
              switch (Id.Map.find(rest, key)) {
              | Some(i) => i
              | None => raise(Overlap)
              };
            (
              Id.Map.remove(rest, key),
              phys_equal(actual, data)
                ? infos : Id.Map.set(infos, ~key, ~data=actual),
            );
          },
        );
      if (Id.Map.mem(other, key)) {
        raise(Overlap);
      };
      (rest, Id.Map.set(other, ~key, ~data=infos));
    },
  );

let finish = (~probe_ids, pass, rest) => {
  let (merged, m) = assemble(pass, rest);
  let (surrounding, other) =
    separate(
      pass.declarations,
      separate(pass.statements, (rest, Id.Map.empty)),
    );
  if (Id.Map.length(merged) != pass.local_size || Id.Map.mem(m, Id.invalid)) {
    raise(Overlap);
  };
  (
    m,
    {
      surrounding,
      other,
      containers: pass.containers,
      bindings: pass.bindings,
      statements: pass.statements,
      declarations: pass.declarations,
      merged,
      probes: probe_ids,
    },
  );
};

/* The let changes came from the very decisions used by assemble.
   For the remaining units compare only identities of local maps. */
let changes = (pass, cache: cache, shards) => {
  let previous = pass.previous;
  let surrounding = join(cache.surrounding, shards);
  let edits = ref(pass.changes);
  let note = (key, before, after) =>
    if (!phys_equal(before, after)) {
      edits :=
        [
          {
            definition: Some(key),
            before,
            after,
          },
          ...edits^,
        ];
    };
  Id.Map.iteri(previous.other, ~f=(~key, ~data) =>
    if (!Id.Map.mem(cache.other, key)) {
      note(key, data, Map.empty);
    }
  );
  Id.Map.iteri(cache.other, ~f=(~key, ~data) =>
    note(
      key,
      Option.value(Id.Map.find(previous.other, key), ~default=Map.empty),
      data,
    )
  );
  let shell = {
    definition: None,
    before: previous.surrounding,
    after: surrounding,
  };
  (
    {
      ...cache,
      surrounding,
    },
    [shell, ...edits^],
  );
};
