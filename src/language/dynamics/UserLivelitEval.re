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

   A command is walked here to its answer (walk), with the splices an
   update makes or sets as effects, and a view's splice reads answered by
   its caller. hazel-jit, when on, compiles a definition instead
   (closed_definition, view_of_command; LivelitProj). */

module F = IdTagged.FreshGrammar;

/* This runs on the page's thread, as the editor draws, so a definition or
   a let it uses that is slow or loops would stop typing until it ended. So
   it stops much sooner than a program's run would (grading allows a
   million steps), and the use's box says so. Running it in the evaluation
   worker instead would make drawing a use wait on a reply. */
let step_limit = 100000;

/* (Matthew, 2026-12-27: "Larger update limit.") An init or an update runs
   once, on an event, not at every redraw as a definition is looked up and
   a view drawn, so it may take longer: a game's update steps the whole
   game, and Gnome Dig's NewGame builds a level. */
let update_step_limit = 1000000;

/* A view can run another member while answering a splice read.
   Each run keeps its own limit and the message for that limit. */
type budget = {
  mutable remaining: int,
  diagnostic: string,
};

let budget = (remaining, diagnostic, ()) => {
  remaining,
  diagnostic,
};

let definition_budget =
  budget(
    step_limit,
    "The definition, the lets it uses and the commands it answered took more than "
    ++ string_of_int(step_limit)
    ++ " steps, too long to run in the editor",
  );

let update_budget =
  budget(
    update_step_limit,
    "The update (or init) and the commands it answered took more than "
    ++ string_of_int(update_step_limit)
    ++ " steps, the limit for an update, too long to run in the editor",
  );

/* e run within the steps left in [budget], which loses the steps it took.
   A member's run and the walk of its command share one budget (run), so a
   command whose continuations keep answering commands stops as one long
   run would.

   The value's functions stay closures (keep_closures). A definition's
   value is a record of closures over the lets before it, each of them
   closures over the lets before that; with every environment substituted
   in, each let's code was copied once per path to it, and Gnome Dig's definition
   became a term of 400,000 nodes, 50 s to make, and each continuation of
   an update as much again, until node ran out of heap. A closure is run
   again as it is. */
let evaluate_within = (~budget: budget, e: Exp.t): result(Exp.t, string) =>
  try(
    switch (
      Evaluator.evaluate_counting_work_limited(
        ~step_limit=budget.remaining,
        ~keep_closures=true,
        ~env=Builtins.env_init,
        e,
      )
    ) {
    | Some(((value, _), steps)) =>
      /* At least one, so every continuation applied costs a step. */
      budget.remaining = budget.remaining - Int.max(steps, 1);
      Ok(value);
    | None =>
      budget.remaining = 0;
      Error(budget.diagnostic);
    }
  ) {
  | exn => Error(Exn.to_string(exn))
  };

let evaluate = (e: Exp.t): result(Exp.t, string) =>
  evaluate_within(~budget=definition_budget(), e);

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

/* View, sizing and event dispatch ask for the same dependency list.
   Cache just the free names of an immutable term. Keep looking up their
   binding sites in the current context on every use. */
module Names =
  Stdlib.Ephemeron.K1.Make({
    type t = Exp.t;
    let equal = phys_equal;
    let hash = Stdlib.Hashtbl.hash;
  });
let names = Names.create(32);
let free_names = def =>
  switch (Names.find_opt(names, def)) {
  | Some(xs) => xs
  | None =>
    let xs = Exp.free_vars(def);
    Names.replace(names, def, xs);
    xs;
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
  List.fold(free_names(def), ~init=Ok(found), ~f=(found, x) =>
    Result.bind(found, ~f=found =>
      switch (Ctx.lookup_var(ctx, x)) {
      | Some({ id: site, _ } as entry) when !Ctx.is_builtin(entry) =>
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

/* term with the lets it depends on, from ctx, where it was checked, around
   it: closed but for the builtins. */
/* Always resolve names against the current statics. If every resolved
   pattern and definition is the same object in the same order, reuse the
   wrapper lets too. The JIT can then recognize the closed term in O(1). */
let close_bindings = {
  let previous = Util.PhysMemo.create();
  let same = ((p, d), (q, e)) => phys_equal(p, q) && phys_equal(d, e);
  (term: Exp.t, deps: list(binding)) => {
    let last =
      Util.PhysMemo.find_or_add(previous, term, ~compute=() => ref(None));
    let bindings = List.map(deps, ~f=d => (d.pat, d.def));
    switch (last^) {
    | Some((prior, closed)) when List.equal(same, prior, bindings) => closed
    | _ =>
      let closed =
        List.fold(bindings, ~init=term, ~f=(body, (pat, def)) =>
          F.Exp.let_(pat, def, body)
        );
      last := Some((bindings, closed));
      closed;
    };
  };
};

let closed_term =
    (~statics_at: Id.t => option(Info.t), ctx: Ctx.t, term: Exp.t)
    : result(Exp.t, string) =>
  /* Innermost first, so each let wraps those inside it. */
  dependencies(~statics_at, ctx, term, [])
  |> Result.map(~f=deps =>
       List.sort(deps, ~compare=(a: binding, b: binding) =>
         Int.compare(b.depth, a.depth)
       )
       |> close_bindings(term)
     );

/* term run with the lets it depends on, from ctx, where it was checked,
   and the last run kept by key while the closed term reads the same. */
let run_closed =
    (
      ~statics_at: Id.t => option(Info.t),
      ~key: Id.t,
      ctx: Ctx.t,
      term: Exp.t,
    )
    : result(Exp.t, string) => {
  let closed = closed_term(~statics_at, ctx, term);
  Result.bind(closed, ~f=closed =>
    switch (Stdlib.Hashtbl.find_opt(ran, key)) {
    | Some((last, result)) when Exp.fast_equal(last, closed) => result
    | Some(_)
    | None =>
      let result = evaluate(closed);
      remember(ran, key, (closed, result));
      result;
    }
  );
};

let definition =
    (~statics_at: Id.t => option(Info.t), ~binder: Id.t, def: Exp.t)
    : result(Exp.t, string) =>
  switch (statics_at(binder)) {
  | Some(InfoPat({ ctx, _ })) =>
    run_closed(~statics_at, ~key=binder, ctx, def)
  /* The binder is the `let ^name` pattern, which statics analyzes. */
  | Some(_)
  | None => Error("The livelit's definition has no statics")
  };

/* The definition with the lets it depends on, unrun, as hazel-jit compiles
   it. */
let closed_definition =
    (~statics_at: Id.t => option(Info.t), ~binder: Id.t, def: Exp.t)
    : result(Exp.t, string) =>
  switch (statics_at(binder)) {
  | Some(InfoPat({ ctx, _ })) => closed_term(~statics_at, ctx, def)
  | Some(_)
  | None => Error("The livelit's definition has no statics")
  };

/* A splice's code runs as a definition does, in the ctx statics checked
   the splice in, which the splice's id finds. */
let splice_value =
    (~statics_at: Id.t => option(Info.t), ~splice: Id.t, code: Exp.t)
    : result(Exp.t, string) =>
  switch (statics_at(splice)) {
  | Some(InfoExp({ ctx, _ })) =>
    run_closed(~statics_at, ~key=splice, ctx, code)
  | Some(_)
  | None => Error("The splice has no statics")
  };

/* Running a command (BuiltinsADT.LivelitCmd). A command is a tree: Pure(x)
   answers x, and every other arm carries a continuation from its own answer
   to the command that follows. The walk applies each continuation to the
   answer and goes on, so a sequence needs no do syntax, and Bind(c, k) runs c
   and hands its answer to k.

   Commands run here, not in the evaluator, as the paper has it (Sec. 3.2):
   making a splice changes the editor, which a run of the program can't. An
   update's splice commands are effects for the caller to apply, all at once,
   so an update that fails halfway changes nothing; a view's are answered by
   the caller, which can see the splices. */

/* What an update asks of the editor: a new splice, by its id, holding the
   code given as text or a hole; or a splice's code replaced. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type splice_effect =
  | NewSplice(string, option(string))
  | SetSplice(string, string);

/* How a view's commands are answered, given the arguments each was given:
   eval_splice's ref, and editor's and result_view's ref and Dim. */
type view_handlers = {
  eval_splice: Exp.t => result(Exp.t, string),
  editor: (Exp.t, Exp.t) => result(Exp.t, string),
  result_view: (Exp.t, Exp.t) => result(Exp.t, string),
};

/* A use drawn where no splice can be shown: each command says so. */
let no_splices: view_handlers = {
  let none = name => Error(name ++ " needs a splice the editor can show");
  {
    eval_splice: _ => none("eval_splice"),
    editor: (_, _) => none("editor"),
    result_view: (_, _) => none("result_view"),
  };
};

/* A value under the layers around it (DHExp.strip_value_wrappers), but a
   function's closure kept: its body needs the environment, which values
   here keep rather than have substituted in (evaluate_within). A
   continuation stripped of it ran with its names unbound. */
let unwrap = (d: Exp.t): Exp.t =>
  DHExp.strip_value_wrappers(~keep_closure=Substitution.is_function, d);

let arm = (name: string, d: Exp.t): option(Exp.t) =>
  switch (Unboxing.unbox(SumWithArg(name), unwrap(d))) {
  | Matches(x) => Some(unwrap(x))
  | IndetMatch
  | DoesNotMatch => None
  };

let pair = (d: Exp.t): option((Exp.t, Exp.t)) =>
  switch (Unboxing.unbox(Tuple(2), unwrap(d))) {
  | Matches([x, y]) => Some((unwrap(x), unwrap(y)))
  | Matches(_)
  | IndetMatch
  | DoesNotMatch => None
  };

let text = (d: Exp.t): option(string) =>
  switch (Unboxing.unbox(Atom(String), unwrap(d))) {
  | Matches(s) => Some(s)
  | IndetMatch
  | DoesNotMatch => None
  };

/* `SpliceRef((id, value))`: the ref to the splice id, whose code had this
   value in the run a view reads, or a hole when there is none yet. */
let splice_ref = UserLivelit.splice_ref;

/* The id a ref names, and its value. */
let of_splice_ref = (r: Exp.t): option((string, Exp.t)) =>
  switch (Option.bind(arm("SpliceRef", r), ~f=pair)) {
  | Some((id, value)) => Option.map(text(id), ~f=id => (id, value))
  | None => None
  };

/* (Matthew and Cyrus, 12-24) A node of a JS(T) computation: one of the
   internal constructors the action builtins make (BuiltinsAct: %Pure, %Bind,
   %Get, %Set, %Each, ...), its name and its argument. */
let js_node = (d: Exp.t): option((string, Exp.t)) =>
  switch (unwrap(d).term) {
  | Ap(Forward, { term: Constructor(c, _), _ }, arg)
      when String.is_prefix(c, ~prefix="%") =>
    Some((c, arg))
  | Constructor(c, _) when String.is_prefix(c, ~prefix="%") =>
    Some((c, F.Exp.tuple([])))
  /* Any other value is no JS node: a program can't write a % name, so only
     the builtins' internal constructors are ones. */
  | _ => None
  };

/* A run of JS(T) that could not take its next step (at a hole): the
   evaluator leaves it as the builtin's call. */
let rec stopped = (v: Exp.t): bool =>
  switch (v.term) {
  | Asc(inner, _)
  | Closure(_, inner)
  | Parens(inner) => stopped(inner)
  | Ap(Forward, { term: BuiltinFun(name), _ }, _) =>
    String.equal(name, BuiltinsAct.run_js_name)
  /* Any other value is what the run answered. */
  | _ => false
  };

let int_of = d => BuiltinsAct.int_of(unwrap(d));

/* The command names other than Pure and Bind, which [step] answers: read
   from the command types' arms, so a new arm is walked here, and a step
   that does not know it says so. */
let step_names = BuiltinsADT.livelit_command_names;

/* What a command asks for next: an answer, with its effects, for the
   continuations waiting on it, innermost first; or a command to walk
   first, with the continuations waiting on its answer. */
type next =
  | Answer(Exp.t, list(splice_effect), list(Exp.t))
  | Descend(Exp.t, list(Exp.t));

/* The helper a command is made by, by its constructor's name. */
let helper_of = (name: string): string =>
  switch (name) {
  | "NewSplice" => "new_splice"
  | "SetSplice" => "set_splice"
  | "EvalSplice" => "eval_splice"
  | "Editor" => "editor"
  | "ResultView" => "result_view"
  /* A command without a helper of its own goes by its constructor. */
  | _ => name
  };

/* What a member says when it gives a command of the other monad, which
   the types let through (a continuation answers any command): which
   command, whose it is, and that this member can't give it. */
let wrong_monad = (~member: string, name: string): string => {
  let whose = String.equal(member, "view") ? "an update's" : "a view's";
  helper_of(name)
  ++ " is "
  ++ whose
  ++ " command: "
  ++ member
  ++ " can't give it";
};

/* Walks the command [cmd] to its answer. [step] answers the commands other
   than Pure and Bind, each with its answer and its effects, or None for one
   this monad doesn't have. [waiting] are the continuations waiting on cmd's
   answer, innermost first. Prepend each batch to [rev_effects] in reverse
   and restore command order once at the end. Each continuation costs at least
   a step of [budget], so a command that never ends stops when the budget does.

   (Matthew and Cyrus, 12-24) In init and update, the command may be a JS(T)
   computation too, which runs only here. It generalizes the commands: a JS
   bind's first part may be one of them (new_splice, foreign_set, ...), and a
   command's continuation may answer a JS computation, so the tree is walked
   as one, each node by what it is. A view is no mutation context: a JS
   computation there is an error. */
let rec walk =
        (
          ~member: string,
          ~step:
             (string, Exp.t) =>
             option(result((Exp.t, list(splice_effect)), string)),
          ~budget: budget,
          ~waiting: list(Exp.t),
          ~rev_effects: list(splice_effect),
          cmd: Exp.t,
        )
        : result((Exp.t, list(splice_effect)), string) => {
  let malformed = name =>
    Error(member ++ "'s " ++ name ++ " is not a command and a continuation");
  /* each(i, j, f) from turn i on, walked here (not by the builtin) so that
     f's turns may be commands too; on the same budget. The effects so far
     are kept newest first, so a long loop adds each turn's in its length. */
  let rec each = (effects_rev, i: int, j: int, f: Exp.t) =>
    if (i >= j) {
      Ok(List.rev(effects_rev));
    } else {
      switch (
        evaluate_within(
          ~budget,
          F.Exp.ap(Operators.Forward, f, F.Exp.int(i)),
        )
      ) {
      | Error(e) => Error(e)
      | Ok(turn) =>
        switch (
          walk(~member, ~step, ~budget, ~waiting=[], ~rev_effects=[], turn)
        ) {
        | Error(e) => Error(e)
        | Ok((_, did)) =>
          each(List.rev_append(did, effects_rev), i + 1, j, f)
        }
      };
    };
  /* A node of a JS computation: %Pure and %Bind as Pure and Bind, %Each
     by each, and any other action (a cell's read or write, an object's
     fields, a new array) by the builtin that runs JS(T). */
  let js_next = (cmd: Exp.t): result(next, string) =>
    switch (js_node(cmd)) {
    | None => Error("Expected " ++ member ++ " to answer a command")
    /* Check the evaluated payload before unwrapping. A callable may
       retain its cast until application. */
    | Some(("%Checked", v)) when !Ascriptions.is_finished(v) =>
      Error("The action returned a value of the wrong type.")
    | Some(("%Checked", v)) => Ok(Answer(v, [], waiting))
    | Some(("%Pure", v)) => Ok(Answer(unwrap(v), [], waiting))
    | Some(("%Bind", body)) =>
      switch (pair(body)) {
      | Some((m, k)) => Ok(Descend(m, [k, ...waiting]))
      | None => Error("malformed bind: expected an action and a continuation")
      }
    | Some(("%Each", body)) =>
      switch (Unboxing.unbox(Tuple(3), body)) {
      | Matches([i, j, f]) =>
        switch (int_of(i), int_of(j)) {
        | (Some(i), Some(j)) =>
          Result.map(each([], i, j, unwrap(f)), ~f=effects =>
            Answer(F.Exp.tuple([]), effects, waiting)
          )
        | _ => Error("each: expected two Ints")
        }
      | Matches(_)
      | IndetMatch
      | DoesNotMatch =>
        Error("malformed each: expected (Int, Int, a function)")
      }
    | Some((name, _)) =>
      switch (
        evaluate_within(
          ~budget,
          F.Exp.ap(
            Operators.Forward,
            F.Exp.builtin_fun(BuiltinsAct.run_js_name),
            cmd,
          ),
        )
      ) {
      | Error(e) => Error("an action: " ++ e)
      | Ok(v) when stopped(v) => Error("an action stopped: " ++ name)
      | Ok(v) => Ok(Answer(v, [], waiting))
      }
    };
  let next: result(next, string) =
    switch (arm("Pure", cmd)) {
    | Some(x) => Ok(Answer(x, [], waiting))
    | None =>
      switch (arm("Bind", cmd)) {
      | Some(body) =>
        switch (pair(body)) {
        | Some((c, k)) => Ok(Descend(c, [k, ...waiting]))
        | None => malformed("Bind")
        }
      | None
          when String.equal(member, "view") && Option.is_some(js_node(cmd)) =>
        Error("A JS computation runs only in a livelit's init and update")
      | None when Option.is_some(js_node(cmd)) => js_next(cmd)
      | None =>
        switch (
          List.find_map(step_names, ~f=name =>
            Option.map(arm(name, cmd), ~f=body => (name, body))
          )
        ) {
        | None => Error("Expected " ++ member ++ " to answer a command")
        | Some((name, body)) =>
          switch (pair(body)) {
          | None => malformed(name)
          | Some((args, k)) =>
            switch (step(name, args)) {
            | None => Error(wrong_monad(~member, name))
            | Some(Error(e)) => Error(e)
            | Some(Ok((x, effects))) =>
              Ok(Answer(x, effects, [k, ...waiting]))
            }
          }
        }
      }
    };
  switch (next) {
  | Error(e) => Error(e)
  | Ok(Descend(c, waiting)) =>
    walk(~member, ~step, ~budget, ~waiting, ~rev_effects, c)
  | Ok(Answer(x, effects, [])) =>
    Ok((x, List.rev_append(rev_effects, effects)))
  | Ok(Answer(x, effects, [k, ...waiting])) =>
    switch (evaluate_within(~budget, F.Exp.ap(Operators.Forward, k, x))) {
    | Error(e) => Error(e)
    | Ok(next) =>
      walk(
        ~member,
        ~step,
        ~budget,
        ~waiting,
        ~rev_effects=List.rev_append(effects, rev_effects),
        next,
      )
    }
  };
};

/* `ForeignRef((id, value))`: foreign data the editor keeps under id
   (ForeignStore), and the value the text last recorded for it. */
let foreign_ref = (id: string, value: Exp.t): Exp.t =>
  F.Exp.ap(
    Operators.Forward,
    F.Exp.constructor("ForeignRef", None),
    F.Exp.tuple([F.Exp.string(id), value]),
  );

let of_foreign_ref = (r: Exp.t): option((string, Exp.t)) =>
  switch (Option.bind(arm("ForeignRef", r), ~f=pair)) {
  | Some((id, value)) => Option.map(text(id), ~f=id => (id, value))
  | None => None
  };

/* (Matthew and Cyrus, 2026-12-16) An update's foreign writes, by id, while
   it runs: foreign_new and foreign_set note values here and foreign_get
   reads them first. They go to ForeignStore when the update has run to its
   model, so one that fails halfway changes nothing, as for splices. The
   model is not rewritten: the ref in it is as it was. */
let foreign_now: Stdlib.Hashtbl.t(string, Exp.t) = Stdlib.Hashtbl.create(4);

/* The value a ref names: this update's write, else ForeignStore's, else
   the value the ref carries. */
let foreign_value = (id: string, ~init: Exp.t): Exp.t =>
  switch (Stdlib.Hashtbl.find_opt(foreign_now, id)) {
  | Some(v) => v
  | None => ForeignStore.get(id, ~init)
  };

/* An UpdateCmd's commands: new_splice mints the splice's id, and set_splice
   names the splice by its ref. foreign_new mints a ForeignRef's id. */
let update_step =
    (name: string, args: Exp.t)
    : option(result((Exp.t, list(splice_effect)), string)) =>
  switch (name) {
  | "NewSplice" =>
    Some(
      switch (pair(args)) {
      | None => Error("new_splice expects (Typ, Option(String))")
      | Some((_typ, init)) =>
        let code =
          switch (arm("Some", init)) {
          | Some(code) =>
            switch (text(code)) {
            | Some(code) => Ok(Some(code))
            | None => Error("new_splice's code is not a string")
            }
          | None => Ok(None)
          };
        Result.map(
          code,
          ~f=code => {
            let id = Id.to_string(Id.mk());
            (splice_ref(id, F.Exp.empty_hole()), [NewSplice(id, code)]);
          },
        );
      },
    )
  | "SetSplice" =>
    Some(
      switch (pair(args)) {
      | None => Error("set_splice expects (SpliceRef, String)")
      | Some((r, code)) =>
        switch (of_splice_ref(r), text(code)) {
        | (None, _) => Error("set_splice expects a SpliceRef")
        | (_, None) => Error("set_splice's code is not a string")
        | (Some((id, _)), Some(code)) =>
          Ok((F.Exp.tuple([]), [SetSplice(id, code)]))
        }
      },
    )
  | "NewForeign" =>
    let id = Id.to_string(Id.mk());
    Stdlib.Hashtbl.replace(foreign_now, id, args);
    Some(Ok((foreign_ref(id, args), [])));
  | "SetForeign" =>
    Some(
      switch (pair(args)) {
      | None => Error("foreign_set expects (ForeignRef, a value)")
      | Some((r, v)) =>
        switch (of_foreign_ref(r)) {
        | None => Error("foreign_set expects a ForeignRef")
        | Some((id, _)) =>
          Stdlib.Hashtbl.replace(foreign_now, id, v);
          Ok((F.Exp.tuple([]), []));
        }
      },
    )
  | "GetForeign" =>
    Some(
      switch (of_foreign_ref(args)) {
      | None => Error("foreign_get expects a ForeignRef")
      | Some((id, init)) => Ok((foreign_value(id, ~init), []))
      },
    )
  /* A view's command, or one no monad has: walk says which. */
  | _ => None
  };

let view_step =
    (handlers: view_handlers, name: string, args: Exp.t)
    : option(result((Exp.t, list(splice_effect)), string)) => {
  let answered = r => Some(Result.map(r, ~f=x => (x, [])));
  let with_dim = f =>
    switch (pair(args)) {
    | Some((r, dim)) => answered(f(r, dim))
    | None => Some(Error(name ++ " expects (SpliceRef, Dim)"))
    };
  switch (name) {
  | "EvalSplice" => answered(handlers.eval_splice(args))
  | "Editor" => with_dim(handlers.editor)
  | "ResultView" => with_dim(handlers.result_view)
  /* foreign_get: what ForeignStore holds under the ref's id, or the value
     the ref carries while nothing is stored */
  | "GetForeign" =>
    Some(
      switch (of_foreign_ref(args)) {
      | None => Error("foreign_get expects a ForeignRef")
      | Some((id, init)) => Ok((ForeignStore.get(id, ~init), []))
      },
    )
  /* An update's command, or one no monad has: walk says which. */
  | _ => None
  };
};

/* value.member applied to args, run, and its command walked. */
let run =
    (
      ~budget=definition_budget(),
      ~member: string,
      ~step,
      value: Exp.t,
      args: list(Exp.t),
    )
    : result((Exp.t, list(splice_effect)), string) => {
  let call =
    List.fold(
      args, ~init=F.Exp.dot(value, F.Label.label(member)), ~f=(f, arg) =>
      F.Exp.ap(Operators.Forward, f, arg)
    );
  Result.bind(
    evaluate_within(~budget, call),
    ~f=walk(~member, ~step, ~budget, ~waiting=[], ~rev_effects=[]),
  );
};

/* Keep continuations closed over their environments while commands run.
   Only the final model crosses back into editable source. */
let model_source = result =>
  Result.map(result, ~f=((model, effects)) =>
    (Substitution.in_exp(Environment.empty, model), effects)
  );

/* An init or update run, its foreign writes noted while it runs and
   written to ForeignStore when it reaches its model. */
let run_update = (~member: string, ~finish, value: Exp.t, args: list(Exp.t)) => {
  Stdlib.Hashtbl.reset(foreign_now);
  let r =
    /* a transaction (BuiltinsAct): a JS computation's writes to arrays and
       objects are undone if the run fails halfway, as its splice and
       foreign effects are never applied */
    BuiltinsAct.transaction(() =>
      switch (
        run(~budget=update_budget(), ~member, ~step=update_step, value, args)
        |> model_source
        |> Result.bind(~f=finish)
      ) {
      | Ok(_) as ok =>
        Stdlib.Hashtbl.iter(ForeignStore.set, foreign_now);
        ok;
      | Error(_) as e =>
        BuiltinsAct.note_stop();
        e;
      | exception exn =>
        Stdlib.Hashtbl.reset(foreign_now);
        BuiltinsAct.note_stop();
        raise(exn);
      }
    );
  Stdlib.Hashtbl.reset(foreign_now);
  r;
};

let init_with = (~finish, value) =>
  run_update(~member="init", ~finish, value, []);
let init_effects =
    (value: Exp.t): result((Exp.t, list(splice_effect)), string) =>
  init_with(~finish=x => Ok(x), value);

let update_with = (~finish, value, model, action) =>
  run_update(~member="update", ~finish, value, [model, action]);

let update_effects =
    (value: Exp.t, model: Exp.t, action: Exp.t)
    : result((Exp.t, list(splice_effect)), string) =>
  update_with(~finish=x => Ok(x), value, model, action);

/* The last answer of view per use, by the use's id: the definition's value
   and the model view was given, and what it answered. A redraw asks for a
   use's drawing twice, for its box's size and for the box (LivelitProj),
   and view runs once: the answer is reused while the value is the one
   definition keeps (phys_equal) and the model reads the same
   (Exp.fast_equal, which ignores ids). */
let viewed: Stdlib.Hashtbl.t(Id.t, (Exp.t, Exp.t, result(Exp.t, string))) =
  Stdlib.Hashtbl.create(8);
/* Both engines can execute foreign_get without changing the model.
   Each cache observes the store independently, even across mode switches. */
let view_lookup = cache => {
  let version = ref(ForeignStore.version^);
  use => {
    if (ForeignStore.version^ != version^) {
      Stdlib.Hashtbl.reset(cache);
      version := ForeignStore.version^;
    };
    Stdlib.Hashtbl.find_opt(cache, use);
  };
};
let lookup = view_lookup(viewed);

let view =
    (
      ~handlers: view_handlers=no_splices,
      ~use: Id.t,
      value: Exp.t,
      model: Exp.t,
    )
    : result(Exp.t, string) => {
  let same = ((v, m, _)) =>
    phys_equal(v, value) && Exp.fast_equal(m, model);
  switch (lookup(use)) {
  | Some((_, _, html) as last) when same(last) => html
  | Some(_)
  | None =>
    let html =
      run(~member="view", ~step=view_step(handlers), value, [model])
      |> Result.map(~f=fst);
    remember(viewed, use, (value, model, html));
    html;
  };
};

/* A view's command, as hazel-jit's compiled view answers it, walked to its
   HTML. */
let view_of_command =
    (~handlers: view_handlers=no_splices, cmd: Exp.t): result(Exp.t, string) =>
  walk(
    ~member="view",
    ~step=view_step(handlers),
    ~budget=definition_budget(),
    ~waiting=[],
    ~rev_effects=[],
    cmd,
  )
  |> Result.map(~f=fst);
