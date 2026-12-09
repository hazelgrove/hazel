open BuiltinsUtil;

/* Built-in functions for Hazel. */

/* The implementation of each builtin function; None for the operators,
   conversions, compares and mods that have no builtin (e.g. poly_eq,
   int_of_int). */
let fn_of: BuiltinFun.t => option(fn) =
  fun
  | Print => Some(BuiltinsBase.print_fn)
  | Fst => Some(BuiltinsBase.fst_fn)
  | Snd => Some(BuiltinsBase.snd_fn)
  | InvertOrd => Some(BuiltinsADT.invert_ord)
  | Num(f) => Some(BuiltinsBase.num_fn(f))
  | String(f) => Some(BuiltinsBase.string_fn(f))
  | Labels(f) => Some(BuiltinsTupleOperations.labels_fn(f))
  | Color(f) => Some(BuiltinsColor.color_fn(f))
  | Op(op) => Operators.builtin_of_op(op) |> Option.map(~f=of_atom_builtin)
  | Convert(from, to_) =>
    Atom.converter(from, to_) |> Option.map(~f=of_atom_builtin)
  | Compare(cls) =>
    Atom.compare_of_cls(cls) |> Option.map(~f=BuiltinsADT.of_atom_compare)
  | Mod(cls) =>
    Atom.mod_of_cls(cls) |> Option.map(~f=of_atom_mod_builtin(cls));

let builtins =
  List.filter_map(BuiltinFun.all, ~f=f =>
    fn_of(f) |> Option.map(~f=fn => Fn(f, fn))
  )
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

let ctx_init: option(Operators.mode) => Ctx.t =
  use_mode => {
    use_mode,
    entries: ctx_entries,
  };

let env_init: Environment.t(Exp.t) =
  builtins
  |> List.map(~f=imp_of_builtin)
  |> List.fold_left(~f=Environment.extend, ~init=Environment.empty);

let closure_env: Environment.t(Exp.t) = env_init;
