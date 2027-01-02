open BuiltinsUtil;

/* Built-in functions for Hazel. */

/* Builtins defined as Hazel terms, in declaration order: each may refer to
   the primitive builtins and to those declared before it, like a prelude. */
let hazel_fns: list(hazel_fn) = BuiltinsList.builtins @ BuiltinsADT.builtins;

let make_fn: BuiltinFun.t => fn =
  fun
  | Print => BuiltinsBase.print_fn
  | Fst => BuiltinsBase.fst_fn
  | Snd => BuiltinsBase.snd_fn
  | InvertOrd => BuiltinsADT.invert_ord
  | Num(f) => BuiltinsBase.num_fn(f)
  | String(f) => BuiltinsBase.string_fn(f)
  | Labels(f) => BuiltinsTupleOperations.labels_fn(f)
  | Color(f) => BuiltinsColor.color_fn(f)
  | Html(f) => BuiltinsHtml.html_fn(f)
  | MapReply(f) => BuiltinsHtml.map_reply_fn(f)
  | Op(op) => of_atom_builtin(Operators.builtin_of_op(op))
  | Convert(c) => of_atom_builtin(Atom.converter(c))
  | Compare(cls) => BuiltinsADT.of_atom_compare(Atom.compare_of_cls(cls))
  | Mod(cls) => mod_fn(cls);

/* Every builtin is built once, at startup, and shared after that, so a
   builtin call doesn't rebuild its record, closures and types. Keyed by
   name: each builtin has its own (Test_BuiltinFun pins that). */
let fn_of: BuiltinFun.t => fn = {
  let built = Hashtbl.create((module String));
  let fn_of = f =>
    Hashtbl.find_or_add(built, BuiltinFun.to_string(f), ~default=() =>
      make_fn(f)
    );
  List.iter(BuiltinFun.all, ~f=f => ignore(fn_of(f): fn));
  fn_of;
};

let primitives =
  (
    List.filter(BuiltinFun.all, ~f=BuiltinFun.in_scope)
    |> List.map(~f=f => Fn(f, fn_of(f)))
  )
  @ List.map(~f=const_builtin, BuiltinsBase.numeric_constants);

let builtins =
  List.sort(
    ~compare=
      (a: builtin, b: builtin) =>
        String.compare(name_of_builtin(b), name_of_builtin(a)),
    primitives @ List.map(~f=hazel_fn_builtin, hazel_fns),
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
          | TheoremEntry(_)
          | LivelitEntry(_) => entry
          },
      ctx_entries,
    );
  let resolve = Typ.resolve_vars(Ctx.of_entries(named));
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
        | TVarEntry({ kind: Abstract | Called(_), _ })
        | TheoremEntry(_)
        | LivelitEntry(_) => entry
        },
    named,
  );
};

/* Made once: every statics ctx extends it, and shares the names of its entries. */
let builtins_ctx = Ctx.of_entries(ctx_entries);

let ctx_init: option(Operators.mode) => Ctx.t =
  Ctx.set_use_mode(builtins_ctx);

/* Each Hazel-defined builtin is closed over the names its body refers to,
   taken from those before it, so they resolve there and not in the scope of
   whoever calls it (a user's `let drop = ...` must not change what `slice`
   does). Left open, the FixF would be closed over the call-site environment
   when it is looked up. Only the names referred to: closing each over all
   those before it doubles the size of the printed term with every builtin. */
let env_init: Environment.t(Exp.t) =
  List.fold_left(
    hazel_fns,
    ~init=
      primitives
      |> List.map(~f=imp_of_builtin)
      |> List.fold_left(~f=Environment.extend, ~init=Environment.empty),
    ~f=(env, f) => {
      let used =
        Exp.free_vars(f.imp.body)
        |> List.filter(~f=x => !String.equal(x, f.imp.self))
        |> List.filter_map(~f=x =>
             Environment.lookup(env, x) |> Option.map(~f=d => (x, d))
           )
        |> Environment.of_list;
      Environment.extend(
        env,
        (f.name, hazel_fn_term(~closure=Some(used), f)),
      );
    },
  );
