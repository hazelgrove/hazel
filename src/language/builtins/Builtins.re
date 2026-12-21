open BuiltinsUtil;

/* Built-in functions for Hazel. */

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

let builtins =
  List.map(BuiltinFun.all, ~f=f => Fn(f, fn_of(f)))
  @ List.map(~f=hazel_fn_builtin, BuiltinsList.builtins)
  @ List.map(~f=hazel_fn_builtin, BuiltinsADT.builtins)
  @ List.map(~f=const_builtin, BuiltinsBase.numeric_constants);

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

/* Every statics ctx ends in this list; index it once (see Ctx.tail_index).
   The index relies on this list never changing after this point. */
let () = Ctx.index_tail(ctx_entries);

let ctx_init: option(Operators.mode) => Ctx.t = use_mode => {
  use_mode,
  entries: ctx_entries,
};

let env_init: Environment.t(Exp.t) =
  builtins
  |> List.map(~f=imp_of_builtin)
  |> List.fold_left(~f=Environment.extend, ~init=Environment.empty);

let closure_env: Environment.t(Exp.t) = env_init;
