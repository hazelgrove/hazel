open Util;

/* A livelit defined in the program, `let ^name = def` (UserLivelit), runs
   in the editor by its members, as in PLDI 2021, Sec. 3.2: a new use
   starts from the model `init` answers, a use's box draws the HTML
   `view(model)` answers, and an action from the box makes the model
   `update(model)(action)` answers, which the editor writes into the
   program in place of the old one, as it does for a built-in livelit.

   The editor runs def together with the definitions it depends on: the
   lets that bind its free variables, and the lets theirs refer to, in
   program order, read from the statics (each `let` as elaborated):

     let x1 = d1 in ... let xn = dn in def

   That term is closed, so it runs under the builtins alone. As Hazel is
   pure, it gives def the value the program's own run gives it, without
   waiting for that run, and a part of the program def doesn't use can't
   stop it by failing or looping. A let anywhere qualifies, even inside a
   function body, as long as what it uses qualifies too. What it can't
   reach is a variable bound by a function's parameter or a case's
   pattern: those have a value only in a run of the program.

   Until splices, a command has only Pure (BuiltinsADT.LivelitCmd), so
   running one is reading its answer.

   After livelits-mvp-core2's LivelitProj (user_view, event_inject), by
   Matthew Hammer with parts by Andrew Blinn, without its splices, foreign
   data, jit and optimistic redraws. */

module F = IdTagged.FreshGrammar;

/* This runs on the page's thread, as the editor draws, so a definition or
   a let it uses that is slow or loops would stop typing until it ended. So
   it stops much sooner than a program's run would (grading allows a
   million steps), and the use's box says so. Running it in the evaluation
   worker instead would make drawing a use wait on a reply. */
let step_limit = 100000;

let evaluate = (e: Exp.t): result(Exp.t, string) =>
  try(
    switch (
      Evaluator.evaluate_and_limit(~step_limit, ~env=Builtins.env_init, e)
    ) {
    | LimitedCompleted((value, _)) => Ok(value)
    | StepLimitExceeded =>
      Error(
        "The definition and the lets it uses took more than "
        ++ string_of_int(step_limit)
        ++ " steps, too long to run in the editor",
      )
    }
  ) {
  | exn => Error(Exn.to_string(exn))
  };

/* The `let` whose pattern binds a variable: the Let's id, how deep it is
   in the program, its elaboration's pattern and definition, and the ctx
   the definition was checked in, which resolves its own free variables. */
type binding = {
  let_id: Id.t,
  depth: int,
  pat: Pat.t,
  def: Exp.t,
  ctx: Ctx.t,
};

/* The binding of variable x, by its binding site. */
let binding_of =
    (~statics_at: Id.t => option(Info.t), x: Var.t, site: Id.t)
    : result(binding, string) => {
  let no_value = "Variable " ++ x ++ " has a value only when the program runs";
  switch (statics_at(site)) {
  | Some(InfoPat({ ctx, ancestors, _ })) =>
    /* The innermost term around the pattern that is not a pattern. */
    let rec enclosing = (ids: list(Id.t)) =>
      switch (ids) {
      | [] => Error(no_value)
      | [id, ...rest] =>
        switch (statics_at(id)) {
        | Some(InfoPat(_)) => enclosing(rest)
        | Some(InfoExp({ elab_term: { term: Let(pat, def, _), _ }, _ })) =>
          Ok({
            let_id: id,
            depth: List.length(rest),
            pat,
            def,
            ctx,
          })
        | Some(InfoExp({ elab_term: { term: Fun(_), _ }, _ })) =>
          Error(
            "Variable "
            ++ x
            ++ " is a function's parameter, which has a value only when the function is applied",
          )
        /* A case's pattern, a module item, or any other binder: only the
           program's run gives what it binds a value. */
        | Some(_)
        | None => Error(no_value)
        }
      };
    enclosing(ancestors);
  /* A site without a pattern's statics, such as a name statics made. */
  | Some(_)
  | None => Error(no_value)
  };
};

/* Whether a variable is bound by the builtins (Builtins.ctx_entries name
   them by the builtin site), which the closed term runs under. */
let is_builtin = (entry: Ctx.var_entry): bool =>
  switch (TyVar.site(entry.name)) {
  | Some(TyVar.Builtin) => true
  | Some(TyVar.Binder(_) | TyVar.PathRoot(_))
  | None => false
  };

/* The lets def depends on, added to found. A name is looked up in the ctx
   def was checked in, so it finds the binding where it stands, not a later
   one of the same spelling: in `let k = 1 in let j = k in let k = 2 in ...`
   j's k is the first. So a let that shadows a builtin, such as
   string_of_int, is the program's, not the builtin. Each let is taken
   once, by its id, however many of its names are used: `let (a, b) = ...`
   goes in whole. */
let rec dependencies =
        (~statics_at, ctx: Ctx.t, def: Exp.t, found: list(binding))
        : result(list(binding), string) =>
  List.fold(Exp.free_vars(def), ~init=Ok(found), ~f=(found, x) =>
    Result.bind(found, ~f=found =>
      switch (Ctx.lookup_var(ctx, x)) {
      | Some({ id: site, _ } as entry) when !is_builtin(entry) =>
        Result.bind(binding_of(~statics_at, x, site), ~f=b =>
          List.exists(found, ~f=(d: binding) => Id.equal(d.let_id, b.let_id))
            ? Ok(found)
            : dependencies(~statics_at, b.ctx, b.def, [b, ...found])
        )
      /* A builtin, which the closed term runs under, or a name unbound. */
      | Some(_)
      | None =>
        switch (Environment.lookup(Builtins.env_init, x)) {
        | Some(_) => Ok(found)
        | None => Error("Variable " ++ x ++ " is not bound")
        }
      }
    )
  );

/* The caches below hold at most this many livelits or uses. One past it
   empties the cache, so the entries of deleted livelits and uses don't
   stay for the session; an entry dropped while in use is just run again. */
let cache_limit = 64;

let remember = (cache: Stdlib.Hashtbl.t(Id.t, 'a), key, data) => {
  let full =
    Stdlib.Hashtbl.length(cache) >= cache_limit
    && !Stdlib.Hashtbl.mem(cache, key);
  if (full) {
    Stdlib.Hashtbl.reset(cache);
  };
  Stdlib.Hashtbl.replace(cache, key, data);
};

/* The last run per livelit, by its binder's id: the closed term run and
   what it gave. A drag rewrites the program at each step, so statics runs
   again and makes every term anew; the result is reused while the closed
   term reads the same (Exp.fast_equal, which ignores ids), and the term is
   run again when the definition or any let it depends on reads otherwise. */
let ran: Stdlib.Hashtbl.t(Id.t, (Exp.t, result(Exp.t, string))) =
  Stdlib.Hashtbl.create(8);

let definition =
    (~statics_at: Id.t => option(Info.t), ~binder: Id.t, def: Exp.t)
    : result(Exp.t, string) => {
  let closed =
    switch (statics_at(binder)) {
    | Some(InfoPat({ ctx, _ })) =>
      dependencies(~statics_at, ctx, def, [])
      |> Result.map(~f=deps
           /* Innermost first, so each let wraps those inside it. */
           =>
             List.sort(deps, ~compare=(a: binding, b: binding) =>
               Int.compare(b.depth, a.depth)
             )
             |> List.fold(~init=def, ~f=(body, d: binding) =>
                  F.Exp.let_(d.pat, d.def, body)
                )
           )
    /* The binder is the `let ^name` pattern, which statics analyzes. */
    | Some(_)
    | None => Error("The livelit's definition has no statics")
    };
  Result.bind(closed, ~f=closed =>
    switch (Stdlib.Hashtbl.find_opt(ran, binder)) {
    | Some((last, result)) when Exp.fast_equal(last, closed) => result
    | Some(_)
    | None =>
      let result = evaluate(closed);
      remember(ran, binder, (closed, result));
      result;
    }
  );
};

/* What a command answers: Pure(x) answers x. */
let answer = (~member: string, cmd: Exp.t): result(Exp.t, string) =>
  switch (
    Unboxing.unbox(SumWithArg("Pure"), DHExp.strip_value_wrappers(cmd))
  ) {
  | Matches(x) => Ok(DHExp.strip_value_wrappers(x))
  | IndetMatch
  | DoesNotMatch => Error("Expected " ++ member ++ " to answer Pure(...)")
  };

/* value.member applied to args, run. */
let run =
    (~member: string, value: Exp.t, args: list(Exp.t))
    : result(Exp.t, string) => {
  let call =
    List.fold(
      args, ~init=F.Exp.dot(value, F.Label.label(member)), ~f=(f, arg) =>
      F.Exp.ap(Operators.Forward, f, arg)
    );
  Result.bind(evaluate(call), ~f=answer(~member));
};

let init = (value: Exp.t): result(Exp.t, string) =>
  run(~member="init", value, []);

/* The last answer of view per use, by the use's id: the definition's value
   and the model view was given, and what it answered. A redraw asks for a
   use's drawing twice, for its box's size and for the box (LivelitProj),
   and view runs once: the answer is reused while the value is the one
   definition keeps (phys_equal) and the model reads the same
   (Exp.fast_equal, which ignores ids). */
let viewed: Stdlib.Hashtbl.t(Id.t, (Exp.t, Exp.t, result(Exp.t, string))) =
  Stdlib.Hashtbl.create(8);

let view =
    (~use: Id.t, value: Exp.t, model: Exp.t): result(Exp.t, string) => {
  let same = ((v, m, _)) => phys_equal(v, value) && Exp.fast_equal(m, model);
  switch (Stdlib.Hashtbl.find_opt(viewed, use)) {
  | Some((_, _, html) as last) when same(last) => html
  | Some(_)
  | None =>
    let html = run(~member="view", value, [model]);
    remember(viewed, use, (value, model, html));
    html;
  };
};

let update =
    (value: Exp.t, model: Exp.t, action: Exp.t): result(Exp.t, string) =>
  run(~member="update", value, [model, action]);
