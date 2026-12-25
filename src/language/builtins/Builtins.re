open BuiltinsUtil;

/* Built-in functions for Hazel. */

/* Builtins defined as Hazel terms, in declaration order: each may refer to
   the primitive builtins and to those declared before it, like a prelude. */
let hazel_fns: list(hazel_fn) = BuiltinsList.builtins @ BuiltinsADT.builtins;

let builtins =
  List.map(~f=fn_builtin, BuiltinsBase.misc_fns)
  @ List.map(~f=fn_builtin, BuiltinsBase.string_fns)
  @ List.map(~f=fn_builtin, BuiltinsBase.pair_fns)
  @ List.map(~f=of_atom_builtin, Atom.converter_builtins)
  @ List.map(~f=fn_builtin, BuiltinsADT.ord_builtins)
  @ List.map(~f=of_atom_builtin, Operators.builtins)
  @ List.map(~f=hazel_fn_builtin, hazel_fns)
  @ List.map(~f=fn_builtin, BuiltinsBase.numeric_fns)
  @ List.map(~f=const_builtin, BuiltinsBase.numeric_constants)
  @ List.map(~f=fn_builtin, BuiltinsTupleOperations.builtins)
  @ List.map(~f=fn_builtin, BuiltinsColor.builtins);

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
  List.map(~f=ctx_entry_of_builtin, builtins)
  @ List.map(~f=entry => Ctx.LivelitEntry(entry), Livelit.livelits)
  @ BuiltinsADT.constructor_entries
  /* Product types, so they get no constructors -- just names the config
     slide can annotate with. */
  @ List.map(
      ~f=((name, typ)) => BuiltinsADT.create_type_alias(name, typ),
      BuiltinsColorScheme.type_aliases,
    );

/* A builtin type is named by the builtin site, and the builtins' types mention
   each other by those names, so nothing a program binds under a builtin's
   written name captures them. */
let ctx_entries = {
  let named =
    List.map(
      ~f=
        fun
        | Ctx.TVarEntry(e) =>
          Ctx.TVarEntry({
            ...e,
            name: TyVar.at(TyVar.written(e.name), Builtin),
          })
        | (VarEntry(_) | ConstructorEntry(_) | LivelitEntry(_)) as entry => entry,
      ctx_entries,
    );
  let resolve = Typ.resolve_vars(Ctx.of_entries(named));
  List.map(
    ~f=
      fun
      | Ctx.TVarEntry({ kind: Singleton(ty), _ } as e) =>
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
      | (TVarEntry({ kind: Abstract | Called(_), _ }) | LivelitEntry(_)) as entry => entry,
    named,
  );
};

/* Made once: every statics ctx extends it, and shares the names of its entries. */
let builtins_ctx = Ctx.of_entries(ctx_entries);

let ctx_init: option(Operators.mode) => Ctx.t =
  Ctx.set_use_mode(builtins_ctx);

let forms_init: forms = List.filter_map(~f=form_of_builtin, builtins);

exception HazelFnNotRecursiveFunction(Var.t);

/* Close each Hazel-defined builtin over the names its body refers to, taken
   from `env` and those before it, so they resolve there and not in the scope
   of whoever calls it (a user's `let drop = ...` must not change what `slice`
   does). Left open, the FixF would be closed over the call-site environment
   when it is looked up. Only the names referred to: closing each over all
   those before it doubles the size of the printed term with every builtin. */
let close_hazel_fns =
    (env: Environment.t(Exp.t), fns: list(hazel_fn)): Environment.t(Exp.t) =>
  List.fold_left(
    fns,
    ~init=env,
    ~f=(env, { name, imp, _ }: hazel_fn) => {
      let (term, rewrap) = Exp.unwrap(with_stable_ids(name, imp));
      switch (term) {
      | FixF(p, body, None) =>
        let used =
          Exp.free_vars(imp)
          |> List.filter_map(~f=x =>
               Environment.lookup(env, x) |> Option.map(~f=d => (x, d))
             )
          |> Environment.of_list;
        Environment.extend(
          env,
          (name, FixF(p, body, Some(used)) |> rewrap),
        );
      | FixF(_, _, Some(_))
      | Invalid(_)
      | EmptyHole
      | MultiHole(_)
      | DynamicErrorHole(_, _)
      | Deferral(_)
      | Undefined
      | Atom(_)
      | DrvQuote(_, _)
      | ListLit(_)
      | Constructor(_, _)
      | Fun(_, _, _, _)
      | TypFun(_, _, _)
      | Tuple(_)
      | LabelLit(_)
      | Dot(_, _)
      | LivelitName(_)
      | Var(_)
      | Let(_, _, _)
      | Theorem(_, _, _)
      | ProofObject(_)
      | Forall(_, _)
      | TyAlias(_, _, _)
      | Use(_, _)
      | Ap(_, _, _)
      | TypAp(_, _)
      | DeferredAp(_, _)
      | If(_, _, _)
      | Seq(_, _)
      | Test(_)
      | HintedTest(_, _)
      | Filter(_, _)
      | Closure(_, _)
      | Parens(_)
      | Projector(_, _)
      | Cons(_)
      | ListConcat(_)
      | UnOp(_, _)
      | BinOp(_, _, _)
      | BuiltinFun(_)
      | Match(_, _)
      | TupleExtension(_, _)
      | Asc(_, _)
      | Module(_)
      | ModuleExp(_, _, _) => raise(HazelFnNotRecursiveFunction(name))
      };
    },
  );

let env_init: Environment.t(Exp.t) = {
  let primitives =
    builtins
    |> List.filter(
         ~f=
           fun
           | Const(_)
           | Fn(_) => true
           | HazelFn(_) => false,
       )
    |> List.map(~f=imp_of_builtin)
    |> List.fold_left(~f=Environment.extend, ~init=Environment.empty);
  close_hazel_fns(primitives, hazel_fns);
};

let closure_env: Environment.t(Exp.t) = env_init;
