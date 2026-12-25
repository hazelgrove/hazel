open BuiltinsUtil;

/* Built-in functions for Hazel. */

/* Builtins defined as Hazel terms, in declaration order: each may refer to
   the primitive builtins and to those declared before it, like a prelude. */
let hazel_fns: list(hazel_fn) = BuiltinsList.builtins @ BuiltinsADT.builtins;

let primitives = () =>
  List.map(~f=fn_builtin, BuiltinsBase.misc_fns)
  @ List.map(~f=fn_builtin, BuiltinsBase.string_fns)
  @ List.map(~f=fn_builtin, BuiltinsBase.pair_fns)
  @ List.map(~f=of_atom_builtin, Atom.converter_builtins)
  @ List.map(~f=fn_builtin, BuiltinsADT.ord_builtins)
  @ List.map(~f=of_atom_builtin, Operators.builtins)
  @ List.map(~f=fn_builtin, BuiltinsBase.numeric_fns)
  @ List.map(~f=const_builtin, BuiltinsBase.numeric_constants())
  @ List.map(~f=fn_builtin, BuiltinsTupleOperations.builtins)
  @ List.map(~f=fn_builtin, BuiltinsColor.builtins);

let builtins =
  List.sort(
    ~compare=
      (a: builtin, b: builtin) =>
        String.compare(name_of_builtin(b), name_of_builtin(a)),
    primitives() @ List.map(~f=hazel_fn_builtin, hazel_fns),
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

/* Every statics ctx ends in this list; index it once (see Ctx.tail_index).
   The index relies on this list never changing after this point. */
let () = Ctx.index_tail(ctx_entries);

let ctx_init: option(Operators.mode) => Ctx.t = use_mode => {
  use_mode,
  entries: ctx_entries,
};

let forms_init: forms = List.filter_map(~f=form_of_builtin, builtins);

/* Each Hazel-defined builtin is closed over the names its body refers to,
   taken from those before it, so they resolve there and not in the scope of
   whoever calls it (a user's `let drop = ...` must not change what `slice`
   does). Left open, the FixF would be closed over the call-site environment
   when it is looked up. Only the names referred to: closing each over all
   those before it doubles the size of the printed term with every builtin. */
let make_env = (): Environment.t(Exp.t) =>
  List.fold_left(
    hazel_fns,
    ~init=
      primitives()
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

/* Signatures above are independent of the engine. Only the values of
   the system integer limits differ. Keep one environment per range. */
let env_for_evaluator = {
  let by_max =
    Memo.general(~hashable=Int.hashable, _max => make_env());
  () => by_max(SInt.max_value());
};

let env_init = env_for_evaluator();
