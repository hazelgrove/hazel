open BuiltinsUtil;

/* Built-in functions for Hazel. */

let builtins =
  List.map(~f=fn_builtin, BuiltinsBase.misc_fns)
  @ List.map(~f=fn_builtin, BuiltinsBase.string_fns)
  @ List.map(~f=fn_builtin, BuiltinsBase.pair_fns)
  @ List.map(~f=of_atom_builtin, Atom.converter_builtins)
  @ List.map(~f=fn_builtin, BuiltinsADT.ord_builtins)
  @ List.map(~f=of_atom_builtin, Operators.builtins)
  @ List.map(~f=hazel_fn_builtin, BuiltinsList.builtins)
  @ List.map(~f=hazel_fn_builtin, BuiltinsADT.builtins)
  @ List.map(~f=fn_builtin, BuiltinsBase.numeric_fns)
  @ List.map(~f=const_builtin, BuiltinsBase.numeric_constants)
  @ List.map(~f=const_builtin, BuiltinsADT.module_builtins)
  @ List.map(~f=const_builtin, BuiltinsADT.monad_ops)
  @ List.map(~f=fn_builtin, BuiltinsTupleOperations.builtins)
  @ List.map(~f=fn_builtin, BuiltinsColor.builtins)
  /* mutable arrays, cells and actions (BuiltinsAct) */
  @ List.map(~f=fn_builtin, BuiltinsAct.fns)
  @ [
    fn_builtin(BuiltinsADT.splice_value),
    fn_builtin(BuiltinsADT.foreign_value),
    fn_builtin(BuiltinsADT.fill_quote),
  ];

let builtins =
  List.sort(
    ~compare=
      (a: builtin, b: builtin) =>
        String.compare(name_of_builtin(b), name_of_builtin(a)),
    builtins,
  );

/* Check for accidental duplicates */
let _ = to_map(builtins);

let ctx_entries =
  /* the builtins of a polymorphic type (run_in and the actions with a scope)
     quantified over their type variables */
  List.map(~f=e => BuiltinsAct.quantify(ctx_entry_of_builtin(e)), builtins)
  @ List.map(~f=entry => Ctx.LivelitEntry(entry), Livelit.livelits)
  @ BuiltinsADT.constructor_entries
  /* the abstract types of arrays, cells and actions */
  @ BuiltinsAct.ctx_entries
  /* Product types, so they get no constructors -- just names the config
     slide can annotate with. */
  @ List.map(
      ~f=((name, typ)) => BuiltinsADT.create_type_alias(name, typ),
      BuiltinsColorScheme.type_aliases,
    );

/* A builtin type or value is named by the builtin site, and the builtins'
   types mention each other by those names, so nothing a program binds
   under a builtin's written name captures them. */
let ctx_entries = {
  let at = (name: TyVar.t) => TyVar.at(TyVar.written(name), Builtin);
  let named =
    List.map(
      ~f=
        (entry: Ctx.entry) =>
          switch (entry) {
          | TVarEntry(e) =>
            Ctx.TVarEntry({
              ...e,
              name: at(e.name),
            })
          | VarEntry(e) =>
            VarEntry({
              ...e,
              name: at(e.name),
            })
          | ConstructorEntry(_)
          | LivelitEntry(_) => entry
          },
      ctx_entries,
    );
  let named_ctx = Ctx.of_entries(named);
  let resolve = Typ.resolve_vars(named_ctx);
  let resolved =
    List.map(
      ~f=
        (entry: Ctx.entry) =>
          switch (entry) {
          | TVarEntry({ kind: Singleton(ty), _ } as e) =>
            Ctx.TVarEntry({
              ...e,
              kind: Singleton(resolve(ty)),
            })
          | VarEntry(e) =>
            VarEntry({
              ...e,
              typ: resolve(e.typ),
            })
          | ConstructorEntry(e) =>
            ConstructorEntry({
              ...e,
              typ: resolve(e.typ),
            })
          | TVarEntry({ kind: Abstract, _ })
          | LivelitEntry(_) => entry
          },
      named,
    );
  /* A builtin module's type (Html's) and the Livelit signature are
     signatures, closed as statics closes a written one. Closing reads a
     path in a signature (`Attr.T` in Html's) through the module it is
     rooted at when that module's type is known, and Html's and Attr's
     mention each other; so they are closed where no builtin module's type
     is known, and their paths stay paths, read when statics reaches them. */
  let open_sig = (ty: Typ.t) =>
    switch (Typ.term_of(ty)) {
    | Sig(Open(_)) => true
    | _ => false
    };
  let closing_ctx =
    Ctx.of_entries(
      List.filter(
        ~f=
          (entry: Ctx.entry) =>
            switch (entry) {
            | VarEntry({ typ, _ })
            | TVarEntry({ kind: Singleton(typ), _ }) => !open_sig(typ)
            | ConstructorEntry(_)
            | TVarEntry({ kind: Abstract, _ })
            | LivelitEntry(_) => true
            },
        resolved,
      ),
    );
  let close = (ty: Typ.t): Typ.t =>
    open_sig(ty) ? Typ.close(closing_ctx, ty) : ty;
  List.map(
    ~f=
      (entry: Ctx.entry) =>
        switch (entry) {
        | TVarEntry({ kind: Singleton(ty), _ } as e) =>
          Ctx.TVarEntry({
            ...e,
            kind: Singleton(close(ty)),
          })
        | VarEntry(e) =>
          VarEntry({
            ...e,
            typ: close(e.typ),
          })
        | ConstructorEntry(_)
        | TVarEntry({ kind: Abstract, _ })
        | LivelitEntry(_) => entry
        },
    resolved,
  );
};

/* Every statics ctx ends in this list; index it once (see Ctx.tail_index).
   The index relies on this list never changing after this point. */
let () = Ctx.index_tail(ctx_entries);

let ctx_init: option(Operators.mode) => Ctx.t = use_mode =>
  Ctx.of_entries(~use_mode, ctx_entries);

let forms_init: forms = List.filter_map(~f=form_of_builtin, builtins);

let env_init: Environment.t(Exp.t) =
  builtins
  |> List.map(~f=imp_of_builtin)
  |> List.fold_left(~f=Environment.extend, ~init=Environment.empty);

let closure_env: Environment.t(Exp.t) = env_init;

/* The names a term refers to that env_init binds: every Var in it, bound
   in the term or not, so it may include a few too many, never too few. */
let builtin_names_in = (e: Exp.t): list(Var.t) => {
  let names = ref([]);
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, e: Exp.t) => {
          switch (e.term) {
          | Var(x) when Option.is_some(Environment.lookup(env_init, x)) =>
            names := [x, ...names^]
          | _ => ()
          };
          continue(e);
        },
      e,
    );
  List.dedup_and_sort(~compare=String.compare, names^);
};

/* env_init cut down to what a closed term needs: the builtins it names,
   and theirs in turn, in env_init's order, so each lookup finds what it
   found in env_init. A Macro use's expansion is closed over the builtin
   environment for hygiene; the whole of it is ~116 KB marshaled to the
   eval worker, and a body names a handful of it. Memoized on the names. */
let env_for_cache: Stdlib.Hashtbl.t(list(Var.t), Environment.t(Exp.t)) =
  Stdlib.Hashtbl.create(8);
let env_for = (e: Exp.t): Environment.t(Exp.t) => {
  let direct = builtin_names_in(e);
  switch (Stdlib.Hashtbl.find_opt(env_for_cache, direct)) {
  | Some(env) => env
  | None =>
    let rec close = (seen, todo) =>
      switch (todo) {
      | [] => seen
      | [x, ...todo] when List.mem(seen, x, ~equal=String.equal) =>
        close(seen, todo)
      | [x, ...todo] =>
        let deps =
          switch (Environment.lookup(env_init, x)) {
          | Some(v) => builtin_names_in(v)
          | None => []
          };
        close([x, ...seen], deps @ todo);
      };
    let needed = close([], direct);
    let env =
      Environment.to_list(env_init)
      |> List.filter(~f=((x, _)) =>
           List.mem(needed, x, ~equal=String.equal)
         )
      |> Environment.of_list;
    Stdlib.Hashtbl.replace(env_for_cache, direct, env);
    env;
  };
};
