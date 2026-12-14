open BuiltinsUtil;

/* Built-in functions for Hazel. */

let builtins =
  List.map(~f=fn_builtin, BuiltinsBase.misc_fns)
  @ List.map(~f=fn_builtin, BuiltinsBase.string_fns)
  @ List.map(~f=fn_builtin, BuiltinsBase.pair_fns)
  @ List.map(~f=of_atom_builtin, Atom.converter_builtins)
  @ List.map(~f=fn_builtin, BuiltinsADT.ord_builtins)
  @ List.map(~f=of_atom_builtin, Operators.builtins)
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

/* The standard library's source reaches every other builtin as
   `$prim.name` and names it publicly. The tuple
   operations stay top-level: their typing rules (custom_statics) would
   not survive projection. */
let prim = "$prim";

let (top_level, prims) =
  List.partition_tf(
    ~f=
      fun
      | Fn({custom_statics: Some(_), _})
      | Fn({name: "from_lvs", _}) => true
      | Fn(_)
      | Const(_) => false,
    builtins,
  );

let prim_entry: Ctx.entry =
  Ctx.VarEntry({
    name: prim,
    typ:
      Fresh.Typ.prod(
        List.map(
          ~f=
            b =>
              Fresh.Typ.tup_label(
                Fresh.Typ.label(name_of_builtin(b)),
                typ_of_builtin(b),
              ),
          prims,
        ),
      ),
    id: Id.invalid,
    custom_statics: None,
  });

let prim_value: Exp.t =
  Fresh.Exp.tuple(
    List.map(
      ~f=
        b => {
          let (name, imp) = imp_of_builtin(b);
          Fresh.Exp.tup_label(Fresh.Exp.label(name), imp);
        },
      prims,
    ),
  );

/* BuiltinFun(name)'s type, for statics: most names are not in the ctx */
let builtin_typ: string => option(Typ.t) = {
  let table = Stdlib.Hashtbl.create(List.length(builtins));
  List.iter(
    ~f=
      b =>
        Stdlib.Hashtbl.replace(
          table,
          name_of_builtin(b),
          typ_of_builtin(b),
        ),
    builtins,
  );
  Stdlib.Hashtbl.find_opt(table);
};

/* without `$prim`: only the library's source (ctx_base) reaches it */
let ctx_entries =
  List.map(~f=ctx_entry_of_builtin, top_level)
  @ List.map(~f=entry => Ctx.LivelitEntry(entry), Livelit.livelits)
  @ BuiltinsADT.constructor_entries
  /* Product types, so they get no constructors -- just names the config
     slide can annotate with. */
  @ List.map(
      ~f=((name, typ)) => BuiltinsADT.create_type_alias(name, typ),
      BuiltinsColorScheme.type_aliases,
    );

let forms_init: forms = List.filter_map(~f=form_of_builtin, builtins);

/* what a program runs against before the library */
let env_base: Environment.t(Exp.t) =
  List.map(~f=imp_of_builtin, top_level)
  |> List.fold(~init=Environment.empty, ~f=Environment.extend);

/* what the library's own source runs against */
let env_prim: Environment.t(Exp.t) =
  Environment.extend(env_base, (prim, prim_value));

/* The Hazel-source standard library (Library.install): its context entries
   go on top of the builtins', its values on top of env_base */
type library = {
  /* lazy: the worker never checks anything */
  entries: Lazy.t(list(Ctx.entry)),
  names: Util.Maps.StringMap.t(unit),
  /* env_base (env_prim with [~prim]) with just these library names
     bound: each definition is evaluated when first needed, so a program
     pays for what it uses however large the library grows */
  env_for: (~prim: bool, list(Var.t)) => Environment.t(Exp.t),
  /* its modules, once evaluated, by name and first item's id (evaluation
     rebuilds a module value's node but keeps its items' ids): a module
     shown (a result stuck inside List.map, a sample) shows as its name */
  modules: ref(list((Var.t, Id.t))),
  /* one context per mode, so memos keyed on context identity
     (Statics.mk, DefStatics) hit until the library changes */
  ctxs: Stdlib.Hashtbl.t(option(Operators.mode), Ctx.t),
  /* the member binding each primitive (`let length = $prim.string_length`
     in String), by path: what a program names it */
  prim_paths: Lazy.t(Stdlib.Hashtbl.t(string, list(Var.t))),
};

let no_library = (): library => {
  entries: Lazy.from_val([]),
  names: Util.Maps.StringMap.empty,
  env_for: (~prim, _) => prim ? env_prim : env_base,
  modules: ref([]),
  ctxs: Stdlib.Hashtbl.create(5),
  prim_paths: lazy(Stdlib.Hashtbl.create(1)),
};

/* which library a program sees: Exercises, Tutorial and grading pin the
   shipped one; Scratch, Documentation and the World see the one edited in
   the browser (LibraryDoc), if any */
[@deriving (show({with_path: false}), sexp, yojson)]
type scope =
  | Shipped
  | Edited
  /* a program holding the library's own items (a world): Edited, and the
     primitives (`$prim`) those reach */
  | Source;

let shipped: ref(library) = ref(no_library());
let edited: ref(option(library)) = ref(None);

/* what the main thread checks and runs against now: the shown mode's
   (Editors) */
let scope: ref(scope) = ref(Edited);

/* [f] against the shipped library */
let pinning = (f: unit => 'a): 'a => {
  let was = scope^;
  scope := Shipped;
  Fun.protect(~finally=() => scope := was, f);
};

let library = (s: scope): library =>
  switch (s, edited^) {
  | (Edited | Source, Some(l)) => l
  | (Edited | Source, None)
  | (Shipped, _) => shipped^
  };

/* an edit sits over the shipped library; a shipped one replaces both */
let install_library =
    (
      ~edit: bool,
      ~entries: Lazy.t(list(Ctx.entry)),
      ~names: list(Var.t),
      ~env_for: (~prim: bool, list(Var.t)) => Environment.t(Exp.t),
      ~modules: ref(list((Var.t, Id.t))),
      ~prim_paths: Lazy.t(Stdlib.Hashtbl.t(string, list(Var.t))),
    )
    : unit => {
  let l = {
    entries,
    names:
      List.fold(names, ~init=Util.Maps.StringMap.empty, ~f=(m, x) =>
        Util.Maps.StringMap.add(x, (), m)
      ),
    env_for,
    modules,
    ctxs: Stdlib.Hashtbl.create(5),
    prim_paths,
  };
  if (edit) {
    edited := Some(l);
  } else {
    shipped := l;
    edited := None;
  };
};

let ctx_init = (use_mode: option(Operators.mode)): Ctx.t => {
  let l = library(scope^);
  switch (Stdlib.Hashtbl.find_opt(l.ctxs, use_mode)) {
  | Some(ctx) => ctx
  | None =>
    let ctx = Ctx.of_entries(~use_mode, Lazy.force(l.entries) @ ctx_entries);
    Stdlib.Hashtbl.replace(l.ctxs, use_mode, ctx);
    ctx;
  };
};

let is_library_name = (~scope as s=scope^, x: Var.t): bool =>
  Util.Maps.StringMap.mem(x, library(s).names);

/* the names [d] mentions that [keep] accepts, once each: a superset of its
   free ones */
let mentioned = (~keep: Var.t => bool, d: Exp.t): list(Var.t) => {
  let seen = Stdlib.Hashtbl.create(16);
  let _ =
    Exp.map_term(
      ~f_exp=
        (cont, e: Exp.t) => {
          switch (e.term) {
          | Var(x) when keep(x) => Stdlib.Hashtbl.replace(seen, x, ())
          | _ => ()
          };
          cont(e);
        },
      d,
    );
  Stdlib.Hashtbl.fold((x, (), acc) => [x, ...acc], seen, []);
};

/* what [d] evaluates against: the builtins and the library names it
   mentions (a mention a binding shadows only costs its evaluation) */
let env_for: (~scope: scope=?, Exp.t) => Environment.t(Exp.t) = {
  /* a request asks twice (reuse prediction, then evaluation) */
  let last = ref(None);
  (~scope as s=scope^, d) => {
    let l = library(s);
    switch (last^) {
    | Some((d', f, s', env))
        when
          phys_equal(d', d) && phys_equal(f, l.env_for) && Poly.equal(s', s) => env
    | _ =>
      let env =
        l.env_for(
          ~prim=Poly.equal(s, Source),
          mentioned(~keep=is_library_name(~scope=s), d),
        );
      last := Some((d, l.env_for, s, env));
      env;
    };
  };
};

/* the whole library, every definition evaluated: what the tests check
   env_for against */
let env_init = (): Environment.t(Exp.t) => {
  let l = library(scope^);
  l.env_for(
    ~prim=false,
    Util.Maps.StringMap.fold((x, (), acc) => [x, ...acc], l.names, []),
  );
};

/* whether a program's environment can bind [name], without evaluating
   the library */
let predefined = (name: Var.t): bool =>
  Option.is_some(Environment.lookup(env_base, name))
  || is_library_name(name);

/* whether a library has evaluated a module yet */
let has_modules = (): bool =>
  !List.is_empty(shipped^.modules^)
  || Option.exists(edited^, ~f=l => !List.is_empty(l.modules^));

/* the library member a primitive's value shows as (`String.length`, not
   `string_length`, which no program can name) */
let prim_path = (p: string): option(list(Var.t)) =>
  switch (
    Option.bind(edited^, ~f=l =>
      Stdlib.Hashtbl.find_opt(Lazy.force(l.prim_paths), p)
    )
  ) {
  | Some(path) => Some(path)
  | None => Stdlib.Hashtbl.find_opt(Lazy.force(shipped^.prim_paths), p)
  };

let library_module_name = (v: Exp.t): option(Var.t) =>
  switch (v.term) {
  | Module([item, ..._]) =>
    let id = Mod.rep_id(item);
    let find = (l: library) =>
      List.find_map(
        ~f=((x, first)) => Id.equal(first, id) ? Some(x) : None,
        l.modules^,
      );
    switch (Option.bind(edited^, ~f=find)) {
    | Some(x) => Some(x)
    | None => find(shipped^)
    };
  | _ => None
  };

/* without the library: what the library's own source is checked against */
let ctx_base: option(Operators.mode) => Ctx.t = {
  let by_mode = Stdlib.Hashtbl.create(5);
  use_mode =>
    switch (Stdlib.Hashtbl.find_opt(by_mode, use_mode)) {
    | Some(ctx) => ctx
    | None =>
      let ctx = Ctx.of_entries(~use_mode, [prim_entry, ...ctx_entries]);
      Stdlib.Hashtbl.replace(by_mode, use_mode, ctx);
      ctx;
    };
};
