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
  is_rec: bool,
  /* Whether the definition was checked against what a signature around it
     expects. */
  is_checked: bool,
};

/* A binding completed once its scope is analyzed: see `let_finish`. */
type let_finished = {
  pattern_type: Typ.t,
  p_elab: Pat.t,
  def_elab: Exp.t,
  marks: list(Mark.t),
  co_ctx: CoCtx.t,
  probe_targets: SubexpProbeTargets.t,
};

/* `type T = def`, analyzed before the scope it binds over: see
   [type_decl_to_info_map]. */
type declaration = {
  /* The declaration, unless its head names no alias. */
  bound: option(TypeDecl.t),
  ctx_scope: Ctx.t, /* binds the alias and its constructors */
  def_info: Info.typ,
  co_ctx: CoCtx.t,
};

/* Only the parts of a binding the rules below actually read. The input
   map starts empty, as for reuse_probe. In particular no lookup inside
   a definition can accidentally read an info from an earlier version. */
type source = {
  syntax: DefinitionInputs.syntax,
  user_pat: option(Pat.t),
  expectation: option(ModuleHelpers.pat_expectation),
  ana_written: bool,
  is_in_filter: bool,
};

type down('a) = {
  source,
  ctx: Ctx.t,
  ancestors: Info.ancestors,
  /* None until a walk first asks. As data and not as a lazy value: that would
     hold what it was made with, the walk before, and so every earlier one. */
  needs: option(DefinitionInputs.t),
  binding: 'a,
  infos: Map.t,
};

type saved = {
  down: down(let_binding),
  uses: CoCtx.t,
  finished: let_finished,
  local: Map.t,
};

type statement = (Info.exp, Exp.t);

type cache = {
  bindings: Id.Map.t(saved),
  statements: Id.Map.t(down(statement)),
  declarations: Id.Map.t(down(declaration)),
  containers: Id.Map.t((Ctx.t, Ctx.t)),
  merged: Map.t,
  probes: Id.Map.t(unit),
};

type pass = {
  previous: cache,
  probe_changes: list(Id.t),
  mutable bindings: Id.Map.t(saved),
  visited: PhysMemo.t(saved, unit),
  mutable remaining: int,
  mutable changed: list(Id.t),
  mutable statements: Id.Map.t(down(statement)),
  mutable declarations: Id.Map.t(down(declaration)),
  mutable containers: Id.Map.t((Ctx.t, Ctx.t)),
  parents: PhysMemo.t(Info.ancestors, (Info.ancestors, bool)),
};

/* Keep only a complete analysis at an item boundary. A container
   delegates to its items. An intermediate type-only pass publishes
   nothing, even for an inner definition. */
let has_items = e => {
  let body = Exp.definition_body(e);
  Exp.is_module(body) || Option.is_some(Exp.item_rest(body));
};
let standalone = (~only_type, pass, def) =>
  switch (pass) {
  | Some(_) when !only_type && !has_items(def) => pass
  | _ => None
  };

/* Consecutive items share the whole ancestor list but its head. */
let same_parents = (pass, old, now) => {
  let rec same = (a, b) =>
    phys_equal(a, b)
    || (
      switch (PhysMemo.find(pass.parents, a)) {
      | Some((prior, equal)) when phys_equal(prior, b) => equal
      | _ =>
        switch (a, b) {
        | ([x, ...xs], [y, ...ys]) => Id.equal(x, y) && same(xs, ys)
        | ([], _)
        | (_, []) => false
        }
      }
    );
  let equal = same(old, now);
  PhysMemo.set(pass.parents, old, (now, equal));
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

let map_infos = (~parents=Option.some, retail, m, infos) =>
  Id.Map.fold(
    infos,
    ~init=Some(m),
    ~f=(~key, ~data, m) => {
      open OptUtil.Syntax;
      let* m = m;
      let+ data = Info.map_ctx(~parents, retail, data);
      Id.Map.set(m, ~key, ~data);
    },
  );

let merge_infos = (a, b) =>
  Id.Map.merge_skewed(a, b, ~combine=(~key as _, _, later) => later);

/* Start from the previous two maps. A replacement is already known
   when the binding finishes. Only if a definition disappeared do we
   have to look for it. Retire ids before inserting any (an id may have
   moved into a different definition). */
let assemble = (pass, rest) => {
  let retire = (local, m) =>
    Id.Map.fold(local, ~init=m, ~f=(~key, ~data as _, m) =>
      Id.Map.remove(m, key)
    );
  let merged = pass.previous.merged;
  let merged =
    if (pass.remaining == 0) {
      merged;
    } else {
      Id.Map.fold(pass.previous.bindings, ~init=merged, ~f=(~key, ~data, m) =>
        if (Option.is_some(PhysMemo.find(pass.visited, data))) {
          m;
        } else {
          pass.bindings = Id.Map.remove(pass.bindings, key);
          retire(data.local, m);
        }
      );
    };
  let merged =
    List.fold(pass.changed, ~init=merged, ~f=(m, key) =>
      switch (Id.Map.find(pass.previous.bindings, key)) {
      | None => m
      | Some(old) =>
        let s = Id.Map.find_exn(pass.bindings, key);
        Id.Map.fold(old.local, ~init=m, ~f=(~key, ~data as _, m) =>
          Id.Map.mem(s.local, key) ? m : Id.Map.remove(m, key)
        );
      }
    );
  let merged =
    List.fold(pass.changed, ~init=merged, ~f=(m, key) =>
      merge_infos(m, Id.Map.find_exn(pass.bindings, key).local)
    );
  (merged, merge_infos(merged, rest));
};

let expected = (source: source) =>
  Option.map(source.expectation, ~f=e => e.ty);

/* Each part by itself: a signature gives a new expectation on every walk, and
   that must not have the definition under it compared node by node. */
let source_equal = (a: source, b: source) => {
  let same_expectation =
      (a: ModuleHelpers.pat_expectation, b: ModuleHelpers.pat_expectation) =>
    List.equal(String.equal, a.names, b.names)
    && FloatLitBits.same_type(a.ty, b.ty);
  /* Structural equality alone equates 0. and -0. */
  let bits = s =>
    FloatLitBits.of_key(
      ~ana=syn,
      ~ctx=Ctx.empty,
      DefinitionInputs.key_term(s.syntax),
    );
  Bool.equal(a.ana_written, b.ana_written)
  && Bool.equal(a.is_in_filter, b.is_in_filter)
  && Option.equal(same_expectation, a.expectation, b.expectation)
  && (
    DefinitionInputs.identical(a.syntax, b.syntax)
    && Option.equal(phys_equal, a.user_pat, b.user_pat)
    || Poly.equal(a.syntax, b.syntax)
    && Poly.equal(a.user_pat, b.user_pat)
    && Poly.equal(bits(a), bits(b))
  );
};

type reuse =
  | Fresh
  | Unchanged
  | Moved(Map.t => option(Map.t));

/* A probe only enters the witness of the expression or pattern at
   its own id. Enclosing rules combine the witnesses again on return. */
let probes_unchanged = (pass, infos) =>
  !List.exists(pass.probe_changes, ~f=Id.Map.mem(infos));

let reuse_down =
    (~pass, ~ctx, ~ancestors, ~map, source, d: down('a))
    : option((down('a), reuse)) => {
  open OptUtil.Syntax;
  let* () =
    source_equal(d.source, source)
    && probes_unchanged(pass, d.infos)
    && Poly.equal(ctx.Ctx.use_mode, d.ctx.use_mode)
      ? Some() : None;
  let same_path = same_parents(pass, d.ancestors, ancestors);
  let same_scope = phys_equal(ctx.entries, d.ctx.entries);
  if (same_path && same_scope) {
    Some((d, Unchanged));
  } else {
    let* needs =
      if (same_scope) {
        Some(d.needs);
      } else {
        /* Still [d]'s own context, or one with the same entries. */
        let needs =
          Option.value_or_thunk(d.needs, ~default=() =>
            DefinitionInputs.inputs(
              ~ctx=d.ctx,
              ~expected=expected(d.source),
              d.source.syntax,
            )
          );
        DefinitionInputs.same(~before=d.ctx, ~after=ctx, needs)
          ? Some(Some(needs)) : None;
      };
    let parents =
      same_path
        ? Option.some : replace_parents(~from=d.ancestors, ~onto=ancestors);
    let retail =
      same_scope ? Option.some : Ctx.retail(~from=d.ctx, ~onto=ctx);
    let* binding = map(~parents, retail, d.binding);
    let move = map_infos(~parents, retail, Map.empty);
    let+ infos = move(d.infos);
    (
      {
        ...d,
        ancestors: same_path ? d.ancestors : ancestors,
        ctx,
        needs,
        binding,
        infos,
      },
      Moved(move),
    );
  };
};

let analyze = (~pass, ~ctx, ~ancestors, ~map, source, old, compute) =>
  switch (
    Option.bind(old, ~f=reuse_down(~pass, ~ctx, ~ancestors, ~map, source))
  ) {
  | Some(hit) => hit
  | None =>
    let (binding, infos) = compute(Map.empty);
    (
      {
        source,
        ctx,
        ancestors,
        needs: None,
        binding,
        infos,
      },
      Fresh,
    );
  };

let map_binding = (~parents, retail, b: let_binding) => {
  open OptUtil.Syntax;
  let* ctx_scope = retail(b.ctx_scope);
  let+ def = Info.map_exp_ctx(~parents, retail, b.def);
  {
    ...b,
    ctx_scope,
    def,
  };
};

let map_statement = (~parents, retail, (info, elab)) =>
  Option.map(Info.map_exp_ctx(~parents, retail, info), ~f=info =>
    (info, elab)
  );

let map_declaration = (~parents, retail, a: declaration) => {
  open OptUtil.Syntax;
  let* ctx_scope = retail(a.ctx_scope);
  let* ctx = retail(a.def_info.ctx);
  let+ ancestors = parents(a.def_info.ancestors);
  {
    ...a,
    ctx_scope,
    def_info: {
      ...a.def_info,
      ctx,
      ancestors,
    },
  };
};

/* If a new analysis exported the same entries, keep the context itself.
   This is what lets the next item skip even looking at its dependencies. */
let share_scope = (before: Ctx.t, scope: Ctx.t, ctx: Ctx.t, b: let_binding) =>
  if (phys_equal(ctx.entries, before.entries)
      && Poly.equal(ctx.use_mode, before.use_mode)
      && List.equal(
           FloatLitBits.same_entry,
           Ctx.added_bindings(b.ctx_scope, ctx).entries,
           Ctx.added_bindings(scope, before).entries,
         )) {
    {
      ...b,
      ctx_scope: scope,
    };
  } else {
    b;
  };

/* A container is always recomputed. If its exports agree, keep their
   identity too: otherwise each following member has to trace every type
   alias back through all the preceding modules. */
let container = (~pass, ~ctx, ~key, binding: let_binding) => {
  let b =
    Option.value_map(
      Id.Map.find(pass.previous.containers, key),
      ~default=binding,
      ~f=((before, scope)) =>
      share_scope(before, scope, ctx, binding)
    );
  pass.containers =
    Id.Map.set(pass.containers, ~key, ~data=(ctx, b.ctx_scope));
  b;
};

/* A chain's pending rules live on the heap. Each step asks for the
   next item and supplies a finish to apply to its answer. Neither
   descent nor return consumes a JS stack frame per item. */
type walk('a) =
  | Done('a)
  | Next(unit => walk('a), 'a => 'a);

let run = step => {
  let rec loop = (pending, step) =>
    switch (step) {
    | Done(result) =>
      List.fold(pending, ~init=result, ~f=(r, finish) => finish(r))
    | Next(next, finish) => loop([finish, ...pending], next())
    };
  loop([], step);
};

let after_step = (step, f) =>
  switch (step) {
  | Done(r) => Done(f(r))
  | Next(next, finish) => Next(next, r => f(finish(r)))
  };

let statement = (~pass, ~ctx, ~ancestors, ~key, source, m, compute) => {
  let (down, _) =
    analyze(
      ~pass,
      ~ctx,
      ~ancestors,
      ~map=map_statement,
      source,
      Id.Map.find(pass.previous.statements, key),
      m => {
        let (info, elab, m) = compute(m);
        ((info, elab), m);
      },
    );
  pass.statements = Id.Map.set(pass.statements, ~key, ~data=down);
  let (info, elab) = down.binding;
  (info, elab, merge_infos(m, down.infos));
};

let prepare = (~pass, ~ctx, ~ancestors, ~key, source, m, compute, finish) => {
  let old = Id.Map.find(pass.previous.bindings, key);
  let (down, kept) =
    analyze(
      ~pass,
      ~ctx,
      ~ancestors,
      ~map=map_binding,
      source,
      Option.map(old, ~f=s => s.down),
      m => {
        let (binding, infos) = compute(m);
        let binding =
          Option.value_map(old, ~default=binding, ~f=s =>
            share_scope(s.down.ctx, s.down.binding.ctx_scope, ctx, binding)
          );
        (binding, infos);
      },
    );
  let complete = (uses, m) => {
    let prior =
      switch (old, kept) {
      | (Some(s), Unchanged | Moved(_))
          when probes_unchanged(pass, s.local) && CoCtx.equal(s.uses, uses) =>
        switch (kept) {
        | Unchanged => Some(s)
        | Moved(move) =>
          Option.map(move(s.local), ~f=local =>
            {
              ...s,
              down,
              local,
            }
          )
        | Fresh => None
        }
      | (Some(_), Fresh | Unchanged | Moved(_))
      | (None, _) => None
      };
    let saved =
      Option.value_or_thunk(
        prior,
        ~default=() => {
          let (finished, local) = finish(down.binding, uses, down.infos);
          let finished =
            switch (old, kept) {
            | (Some(s), Unchanged | Moved(_)) => {
                ...finished,
                def_elab: s.finished.def_elab,
              }
            | (Some(_), Fresh)
            | (None, _) => finished
            };
          {
            down,
            uses,
            finished,
            local,
          };
        },
      );
    let kept =
      switch (old) {
      | Some(s) when Option.is_none(PhysMemo.find(pass.visited, s)) =>
        PhysMemo.set(pass.visited, s, ());
        pass.remaining = pass.remaining - 1;
        phys_equal(s, saved);
      | Some(_)
      | None => false
      };
    if (!kept) {
      pass.changed = [key, ...pass.changed];
      pass.bindings = Id.Map.set(pass.bindings, ~key, ~data=saved);
    };
    (saved.finished, m);
  };
  (down.binding, m, complete);
};

let declaration = (~pass, ~ctx, ~ancestors, ~key, source, m, compute) => {
  let old = Id.Map.find(pass.previous.declarations, key);
  let (d, _) =
    analyze(
      ~pass,
      ~ctx,
      ~ancestors,
      ~map=map_declaration,
      source,
      old,
      compute,
    );
  pass.declarations = Id.Map.set(pass.declarations, ~key, ~data=d);
  (d.binding, merge_infos(m, d.infos));
};

let start = (~previous, ~probe_ids) => {
  let previous =
    switch (previous) {
    | Some(c) => c
    | None => {
        bindings: Id.Map.empty,
        statements: Id.Map.empty,
        declarations: Id.Map.empty,
        containers: Id.Map.empty,
        merged: Map.empty,
        probes: probe_ids,
      }
    };
  let probe_changes =
    if (Id.Map.equal(Unit.equal, previous.probes, probe_ids)) {
      [];
    } else {
      let diff = (a, b) =>
        Id.Map.keys(a) |> List.filter(~f=id => !Id.Map.mem(b, id));
      diff(previous.probes, probe_ids) @ diff(probe_ids, previous.probes);
    };
  let pass = {
    previous,
    probe_changes,
    bindings: previous.bindings,
    visited: PhysMemo.create(),
    remaining: Id.Map.length(previous.bindings),
    changed: [],
    statements: Id.Map.empty,
    declarations: Id.Map.empty,
    containers: Id.Map.empty,
    parents: PhysMemo.create(),
  };
  pass;
};

let finish = (~probe_ids, pass, m) => {
  let (merged, m) = assemble(pass, m);
  (
    m,
    {
      bindings: pass.bindings,
      statements: pass.statements,
      declarations: pass.declarations,
      containers: pass.containers,
      merged,
      probes: probe_ids,
    },
  );
};
