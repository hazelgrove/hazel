/* (^ticket(766)) Mixed mode, a first step: the interpreter keeps running the program, around its holes, with probes and
   the stepper as they are, and calls the program's complete functions compiled, as it calls builtins.

   Which functions: a let at the top of the program (a chain of lets and type aliases, before its first other form), or
   a member of a module bound there, that binds a name to a function whose whole type is declared,
   let f : A -> B = fun ... , with no unknown in it. The
   declared result type reads the compiled answer back (a JS number does not say whether it was an Int or a Float). Each
   is compiled with the ones accepted before it and the type aliases among them, so it may call them; a function that
   names anything else (an earlier let that is not such a function, say) is not compiled, and the reason kept.

   How it is called: the program is rewritten so that the interpreter still evaluates each such definition to its own
   value (a closure), then hands that value to a builtin made at run time (Builtins.made_at_run_time), which keeps it
   and gives back another, the compiled function, which the rest of the program sees under the name. Applying that
   builtin carries the argument into JS, runs the compiled function under a budget, and carries the answer back by the
   declared result type. On any stop (an argument that will not carry, a hole in it say; an invalid operation; the
   budget; an answer that will not carry back) it falls back for that call alone: it gives back the application of the
   interpreter's own closure to the same argument, and the interpreter evaluates that as it would have anyway.
   Running a call again is safe because a compiled run changes nothing the interpreter can see. Actions (BuiltinsAct)
   do write arrays and objects, so this rests on an invariant: the interpreter's arrays and objects never cross into
   compiled code. An argument holding one's handle (a constructor %arr:N or %obj:N) does not carry into JS
   (HazelJitValue.to_js), so the call falls back before it runs; and arrays, cells and objects that compiled code made
   never come back (HazelJitValue.is_record rejects them, so the call falls back). A change that lets either cross
   must make the fallback undo the compiled run's writes, or stop falling back after one.

   Not yet: a setting in the app, and anything but the evaluator tests' sweep (Test_HazelJit_Agree) and Test_HazelJit
   using it. The stepper's view of a function's calls is the interpreter's no longer once it is compiled: one call is one
   builtin step. Probes still work if rewrite gets ~targets: the compiled call records their samples
   and hands them to the interpreter. A type error inside a compiled function is not looked for here. */
open Js_of_ocaml;
module U = Js.Unsafe;

/* what the last rewrite compiled, by name, and why each other candidate was not */
let compiled_names: ref(list(string)) = ref([]);
let not_compiled: ref(list((string, string))) = ref([]);
/* calls made through a compiled function, and those that fell back to the interpreter, since the counts were reset */
let calls = ref(0);
let fallbacks = ref(0);
/* (^ticket(769)) calls whose argument held a hole, run by a function's checked version; checked versions compiled */
let hole_calls = ref(0);
let checked_made = ref(0);
let fallback_reasons: Stdlib.Hashtbl.t(string, int) =
  Stdlib.Hashtbl.create(8);
let reset_counts = () => {
  calls := 0;
  fallbacks := 0;
  hole_calls := 0;
  checked_made := 0;
  Stdlib.Hashtbl.reset(fallback_reasons);
};

/* a compiled call's budget, in the worker: the calls compiled code may make, and its time */
let fuel = 50_000_000;
let ms = 1000.;
let with_budget = (f: unit => 'a): 'a => {
  let r = Lazy.force(HazelJitValue.runtime);
  let off = () => ignore(U.meth_call(r, "unlimit", [||]));
  ignore(U.meth_call(r, "limit", [|U.inject(fuel), U.inject(ms)|]));
  switch (f()) {
  | v =>
    off();
    v;
  | exception exn =>
    off();
    raise(exn);
  };
};

let rec strip = (e: Exp.t): Exp.t =>
  switch (Exp.term_of(e)) {
  | Parens(e)
  | Asc(e, _) => strip(e)
  | _ => e
  };
let rec is_function = (e: Exp.t): bool =>
  switch (Exp.term_of(e)) {
  | Fun(_) => true
  | Parens(e)
  | Asc(e, _)
  | FixF(_, e, _) => is_function(e)
  | _ => false
  };
let rec name_of = (p: Pat.t): option(string) =>
  switch (Pat.term_of(p)) {
  | Var(x) => Some(x)
  | Parens(p)
  | Asc(p, _) => name_of(p)
  | _ => None
  };
/* a declared function type's parameter and result */
let rec arrow_parts = (t: Typ.t): option((Typ.t, Typ.t)) =>
  switch (Typ.term_of(t)) {
  | Parens(t) => arrow_parts(t)
  | Arrow(a, b) => Some((a, b))
  | _ => None
  };
let has_unknown = (t: Typ.t): bool => {
  let found = ref(false);
  let _ =
    Typ.map_term(
      ~f_typ=
        (cont, t) => {
          switch (Typ.term_of(t)) {
          | Unknown(_) => found := true
          | _ => ()
          };
          cont(t);
        },
      t,
    );
  found^;
};
/* the declared type's parameter and result: an ascription on the name, or around the definition; and (^ticket(769)) the
   whole type itself, the very one the interpreter's let casts the function to */
let declared_result = (p: Pat.t, def: Exp.t): option((Typ.t, Typ.t, Typ.t)) => {
  let rec of_pat = (p: Pat.t) =>
    switch (Pat.term_of(p)) {
    | Parens(p) => of_pat(p)
    | Asc(p, t) =>
      switch (arrow_parts(t)) {
      | Some((a, b)) when !has_unknown(t) => Some((a, b, t))
      | _ => of_pat(p)
      }
    | _ => None
    };
  let rec of_exp = (e: Exp.t) =>
    switch (Exp.term_of(e)) {
    | Parens(e) => of_exp(e)
    | Asc(e, t) =>
      switch (arrow_parts(t)) {
      | Some((a, b)) when !has_unknown(t) => Some((a, b, t))
      | _ => of_exp(e)
      }
    | _ => None
    };
  switch (of_pat(p)) {
  | Some(_) as r => r
  | None => of_exp(def)
  };
};

type entry = {
  fn: U.any,
  ts: HazelJitValue.types,
  param: Typ.t,
  result: Typ.t,
  /* (^ticket(769)) the whole declared type, for a fallback's cast of the function */
  fn_type: Typ.t,
  closure: ref(option(Exp.t)),
  /* (^ticket(769)) what was compiled, for the checked version, made the first time a call's argument holds a hole */
  unit_: Exp.t,
  checked_fn: ref(option(result(U.any, string))),
  /* (^ticket(769), step 2) a hole compiled in it: fn is checked already, and its answers may hold its holes */
  holes: bool,
  /* The probes this function was compiled with */
  targets: Sample.targets,
};

/* (^ticket(769)) Casts as the interpreter makes them, by its own cast step (Ascriptions), so that a hole, or a stuck
   answer, shows in mixed mode the casts it shows in the interpreter alone (CI 45709997915 and 45710016850: six answers
   parted in casts only, (? : Int) for ?, (1 : Int) for 1). The interpreter's let casts a function to its declared type:
   its pattern and its body each cast (Ascriptions, a Fun at an Arrow), so the argument is bound cast all the way down
   (PatternMatch, transition_multiple: a number's cast gone, a hole's kept) and the answer is cast to the result type,
   which, pushed into a stuck answer one step, shows as (1 : Int) in its branches. cast_all is that cast, for a call run
   compiled; a fallback applies the function so cast itself (fall_back). */
let cast_all = (e: Exp.t, t: Typ.t): Exp.t =>
  Ascriptions.transition_multiple(Exp.fresh(Asc(e, t)));

let fall_back = (why: string, entry: entry, arg: Exp.t): option(Exp.t) => {
  incr(fallbacks);
  Stdlib.Hashtbl.replace(
    fallback_reasons,
    why,
    1
    + Option.value(
        ~default=0,
        Stdlib.Hashtbl.find_opt(fallback_reasons, why),
      ),
  );
  /* the interpreter's own closure, cast to the function's whole declared type as the interpreter's let casts it, applied
     to the argument as it came: so its run is the interpreter alone's, casts and all (let inc : Int -> Int = ... in inc(?)
     is (? : Int) + 1, CI 11-17; (^ticket(769)) a stuck answer's branches (1 : Int), and a type the very one, ids and all,
     CI 45714537252) */
  switch (entry.closure^) {
  | Some(c) =>
    Some(
      Exp.fresh(
        Ap(
          Forward,
          Ascriptions.transition_multiple(Exp.fresh(Asc(c, entry.fn_type))),
          arg,
        ),
      ),
    )
  /* the keep-builtin runs before the compiled one is bound, so this cannot happen; were it to, a stuck builtin call
     would hide it */
  | None =>
    raise(
      EvaluatorError.Exception(
        InvalidBuiltin("%jit: fell back before its closure was kept"),
      ),
    )
  };
};

/* (^ticket(769)) a function's checked version: the same unit compiled with HazelJit.checked, so that a hole carried in
   stops the run where the code would look inside it, and the call is the interpreter's */
let checked_of = (entry: entry): result(U.any, string) =>
  switch (entry.checked_fn^) {
  | Some(r) => r
  | None =>
    let r =
      switch (
        HazelJit.compile_full(
          ~checked=true,
          ~holes=true,
          ~targets=entry.targets,
          ~env=Builtins.env_init,
          entry.unit_,
        )
      ) {
      | exception (HazelJit.Unsupported(why)) => Error(why)
      | c =>
        switch (HazelJitValue.instantiate(c.src)) {
        | exception exn => Error(HazelJitValue.message(exn))
        | fn => Ok(fn)
        }
      };
    incr(checked_made);
    entry.checked_fn := Some(r);
    r;
  };

/* Run the compiled call while collecting probe samples. Returns the answer, the raw samples,
   and how many steps they use. With no probes, it just runs the call. */
let with_probes = (entry: entry, run: unit => U.any): (U.any, U.any, int) =>
  if (Id.Map.is_empty(entry.targets)) {
    (run(), U.inject(Js.null), 0);
  } else {
    let r = Lazy.force(HazelJitValue.runtime);
    U.set(r, "probes", U.inject(Js.array([||])));
    U.set(r, "cs", U.inject(Js.null));
    U.set(r, "t", U.inject(0));
    Stdlib.Fun.protect(
      ~finally=() => U.set(r, "probes", U.inject(Js.null)),
      () => {
        let v = run();
        (v, U.get(r, "probes"), HazelJitValue.int_of(U.get(r, "t")));
      },
    );
  };

/* Turn the raw JS samples into interpreter samples.
   - Values are converted without type info, so a whole-number Float comes back as an Int.
   - Each sample's call stack is placed on top of the interpreter's stack at the call.
   - Functions in the variables are not converted (probes hide them anyway).
   If anything fails to convert, this raises and the call falls back to the interpreter. */
let samples_of =
    (entry: entry, kept: U.any): list((CallStack.t, int) => Sample.t) =>
  if (HazelJitValue.is_null(kept)) {
    [];
  } else {
    let id_of = (v: U.any): Id.t =>
      Option.value_exn(Id.of_string(Js.to_string(U.coerce(v))));
    let back = (v: U.any): Exp.t =>
      String.equal(HazelJitValue.typeof(v), "function")
        ? Exp.fresh(BuiltinFun("%jit-opaque"))
        : HazelJitValue.of_js(entry.ts, None, v);
    let rec calls = (cs: U.any): CallStack.t =>
      HazelJitValue.is_null(cs)
        ? []
        : [
          CallStack.{
            id: id_of(U.get(cs, "i")),
            name: None,
            fn_def_id: None,
          },
          ...calls(U.get(cs, "u")),
        ];
    List.map(
      HazelJitValue.js_list(kept),
      ~f=s => {
        let at = U.get(s, _);
        let id = id_of(at(0));
        let (t0, t1) = (
          HazelJitValue.int_of(at(1)),
          HazelJitValue.int_of(at(2)),
        );
        let value = back(at(3));
        let rec env = (vs: list(U.any)): Environment.t(Exp.t) =>
          switch (vs) {
          | [x, v, ...rest] =>
            Environment.extend(
              env(rest),
              (Js.to_string(U.coerce(x)), back(v)),
            )
          | _ => Environment.empty
          };
        let env = env(HazelJitValue.js_list(at(4)));
        let stack = calls(at(5));
        let spec = Id.Map.find(id, entry.targets);
        (call_stack: CallStack.t, step: int) =>
          Sample.mk(
            ~step_start=step + t0,
            ~step_end=step + t1,
            id,
            value,
            env,
            stack @ call_stack,
            spec,
          );
      },
    );
  };

/* the compiled function applied: into JS, run, back by the declared result type; or the interpreter's own closure. (^ticket(769))
   An argument holding a hole crosses with the hole opaque, and runs the checked version. */
let call = (entry: entry, arg: Exp.t): option(Exp.t) => {
  incr(calls);
  /* Clear any samples left over from an earlier call */
  Builtins.run_time_samples := ([], 0);
  HazelJitValue.opaque_begin();
  Stdlib.Fun.protect(~finally=HazelJitValue.opaque_end, () => {
    switch (HazelJitValue.to_js(arg)) {
    | exception _ =>
      fall_back("an argument that does not carry into JS", entry, arg)
    | js_arg =>
      let holes = HazelJitValue.opaque_count() > 0;
      /* (^ticket(769)) a hole met: the argument converted again, cast all the way down, so each hole carries the cast
         the interpreter's answer would show; a call with no hole is converted once, as before */
      let js_arg =
        holes
          ? {
            HazelJitValue.opaque_begin();
            HazelJitValue.to_js(cast_all(arg, entry.param));
          }
          : js_arg;
      switch (holes ? checked_of(entry) : Ok(entry.fn)) {
      | Error(why) =>
        fall_back("a hole, and no checked version: " ++ why, entry, arg)
      | Ok(fn) =>
        if (holes) {
          incr(hole_calls);
        };
        switch (
          with_probes(entry, () =>
            with_budget(() => U.fun_call(fn, [|js_arg|]))
          )
        ) {
        | exception exn =>
          let m = HazelJitValue.message(exn);
          let why =
            String.length(m) > 40
              ? String.sub(m, ~pos=0, ~len=40) ++ "..." : m;
          fall_back("the compiled run stopped: " ++ why, entry, arg);
        | (v, kept, steps) =>
          HazelJitValue.holes_back := entry.holes;
          switch (
            HazelJitValue.of_js(entry.ts, Some(entry.result), v),
            samples_of(entry, kept),
          ) {
          | exception _ =>
            HazelJitValue.holes_back := false;
            fall_back("an answer that does not carry back", entry, arg);
          | (e, samples) =>
            HazelJitValue.holes_back := false;
            Builtins.run_time_samples := (samples, steps);
            /* (^ticket(769)) an answer that may hold a hole, cast to the declared result type as the interpreter casts it */
            Some(holes || entry.holes ? cast_all(e, entry.result) : e);
          };
        };
      };
    }
  });
};

let made = ref(0);

/* The program rewritten for mixed mode, and the names compiled. The candidates are the lets at its top, and the members
   of its modules (each module's own, seen with what is in scope there); the chain compiled for each is the ones
   accepted before it, with the type aliases among them, ending in its name. ~targets: the probes to
   compile in, so compiled calls still record probe samples. */
let rewrite = (~targets=Sample.no_targets, program: Exp.t): Exp.t => {
  compiled_names := [];
  not_compiled := [];
  /* (Cyrus's review of #2859, bug 6: resetting Builtins.made_at_run_time here wiped the builtins of programs rewritten
     before, and evaluating one of them again raised InvalidBuiltin. Each compiled name has its own number (made), so the
     table keeps them all.) */
  /* the accepted definitions in scope, newest first: the names each binds, and its let (a pattern and definition) or type
     alias */
  let chain: ref(list((list(string), Exp.t => Exp.t))) = ref([]);
  let unit_for = (last: Exp.t): Exp.t =>
    List.fold_left(chain^, ~init=last, ~f=(body, (_, wrap)) => wrap(body));
  /* (Cyrus's review of #2859, bug 1) a binding not compiled still shadows: the older definitions of the names its pattern
     binds leave the chain, so a later function's unit does not take one of them for the name (with them gone, the name is
     free there, and that function is the interpreter's) */
  let shadow = (p: Pat.t): unit => {
    let names = Pat.bound_vars(p);
    if (!List.is_empty(names)) {
      chain :=
        List.filter(chain^, ~f=((bound, _)) =>
          !List.exists(bound, ~f=n => List.mem(names, n, ~equal=String.equal))
        );
    };
  };
  /* a definition of a function with its whole type declared, compiled: the pattern and definition that replace it */
  let accept = (p: Pat.t, def: Exp.t): option((Pat.t, Exp.t)) =>
    switch (name_of(p), declared_result(p, def), is_function(strip(def))) {
    | (Some(f), Some((param, result, fn_type)), true) =>
      let unit = Exp.fresh(Let(p, def, Exp.fresh(Var(f)))) |> unit_for;
      switch (
        HazelJit.compile_full(
          ~holes=true,
          ~targets,
          ~env=Builtins.env_init,
          unit,
        )
      ) {
      | exception (HazelJit.Unsupported(why)) =>
        not_compiled := [(f, why), ...not_compiled^];
        None;
      | c =>
        switch (HazelJitValue.instantiate(c.src)) {
        | exception exn =>
          not_compiled :=
            [
              (f, "its JS did not run: " ++ HazelJitValue.message(exn)),
              ...not_compiled^,
            ];
          None;
        | fn =>
          incr(made);
          let n = string_of_int(made^);
          let entry = {
            fn,
            ts: HazelJitValue.types_of(c),
            param,
            result,
            fn_type,
            closure: ref(None),
            unit_: unit,
            /* (^ticket(769), step 2) a unit with a hole is compiled checked already (HazelJit.compile_full) */
            checked_fn: ref(c.holes ? Some(Ok(fn)) : None),
            holes: c.holes,
            targets,
          };
          let compiled_name = "%jit:" ++ f ++ ":" ++ n;
          let keep_name = "%jit-keep:" ++ f ++ ":" ++ n;
          Stdlib.Hashtbl.replace(Builtins.made_at_run_time, compiled_name, arg =>
            call(entry, arg)
          );
          Stdlib.Hashtbl.replace(
            Builtins.made_at_run_time,
            keep_name,
            closure => {
              entry.closure := Some(closure);
              Some(Exp.fresh(BuiltinFun(compiled_name)));
            },
          );
          chain := [([f], (b => Exp.fresh(Let(p, def, b)))), ...chain^];
          compiled_names := [f, ...compiled_names^];
          /* (a bare name: the definition's own ascription, kept, cast the builtin's answers again, and a stuck answer
             showed the cast, (10 / 0 : Int), where the interpreter alone has none; CI 11-17) */
          Some((
            Pat.fresh(Var(f)),
            Exp.fresh(Ap(Forward, Exp.fresh(BuiltinFun(keep_name)), def)),
          ));
        }
      };
    | (Some(f), None, true) =>
      not_compiled :=
        [(f, "its whole type is not declared"), ...not_compiled^];
      None;
    | _ => None
    };
  let rec go = (e: Exp.t): Exp.t =>
    switch (Exp.term_of(e)) {
    /* (dev: module M = { ... } in body is its own form) the module's members, then the rest */
    | ModuleExp(mp, def, body) => {
        ...e,
        term: ModuleExp(mp, into(def), go(body)),
      }
    | TyAlias(tp, t, body) =>
      chain := [([], (b => Exp.fresh(TyAlias(tp, t, b)))), ...chain^];
      {
        ...e,
        term: TyAlias(tp, t, go(body)),
      };
    | Let(p, def, body) =>
      switch (accept(p, def)) {
      | Some((p', def')) => {
          ...e,
          term: Let(p', def', go(body)),
        }
      | None =>
        shadow(p);
        {
          ...e,
          term: Let(p, into(def), go(body)),
        };
      }
    | _ => e
    }
  /* a module's members, each module seen with what is in scope where it is; the chain as it was after it */
  and into = (def: Exp.t): Exp.t =>
    switch (Exp.term_of(def)) {
    | Parens(d) => {
        ...def,
        term: Parens(into(d)),
      }
    | Asc(d, t) => {
        ...def,
        term: Asc(into(d), t),
      }
    | Module(items) =>
      let saved = chain^;
      let items = List.map(items, ~f=member);
      chain := saved;
      {
        ...def,
        term: Module(items),
      };
    /* (dev's statics lower a module's body to nested lets and type aliases ending in a labeled tuple of its members,
       Statics.re's Module case) its members, walked as the program's own lets are; the chain as it was after it */
    | Let(_)
    | TyAlias(_) =>
      let saved = chain^;
      let def = go(def);
      chain := saved;
      def;
    | _ => def
    }
  and member = (item: Mod.t): Mod.t =>
    switch (item.term) {
    | ModLet(p, def) =>
      switch (accept(p, def)) {
      | Some((p', def')) => {
          ...item,
          term: ModLet(p', def'),
        }
      | None =>
        shadow(p);
        {
          ...item,
          term: ModLet(p, into(def)),
        };
      }
    | ModType(tp, t) =>
      chain := [([], (b => Exp.fresh(TyAlias(tp, t, b)))), ...chain^];
      item;
    | ModuleMod(mp, def) => {
        ...item,
        term: ModuleMod(mp, into(def)),
      }
    | _ => item
    };
  let out = go(program);
  compiled_names := List.rev(compiled_names^);
  not_compiled := List.rev(not_compiled^);
  out;
};
