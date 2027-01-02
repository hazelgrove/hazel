open Util;

[@deriving (show({ with_path: false }), sexp)]
type const = {
  name: Var.t,
  typ: Typ.term,
  imp: DHExp.t,
};

/* A builtin implemented in OCaml; Builtins.fn_of gives each BuiltinFun.t's. */
[@deriving (show({ with_path: false }), sexp)]
type fn = {
  arg: Typ.term,
  ret: Typ.term,
  imp: DHExp.t => option(DHExp.t),
  custom_statics: option(Ctx.custom_statics),
};

[@deriving (show({ with_path: false }), sexp)]
type fixpoint = {
  self: Var.t,
  body: Exp.t,
};

[@deriving (show({ with_path: false }), sexp)]
type hazel_fn = {
  name: string,
  arg: Typ.term,
  ret: Typ.term,
  str: string,
  imp: fixpoint,
};

[@deriving (show({ with_path: false }), sexp)]
type builtin =
  | Const(const)
  | Fn(BuiltinFun.t, fn)
  | HazelFn(hazel_fn);

module Fresh = IdTagged.FreshGrammar;

let const_builtin = x => Const(x);
let hazel_fn_builtin = x => HazelFn(x);

let fixpoint = (self: Var.t, body: Exp.t): fixpoint => {
  self,
  body,
};

let ctx_entry_of_builtin: builtin => Ctx.entry =
  fun
  | Const({ name, typ, _ }) =>
    Ctx.VarEntry({
      name: TyVar.of_written(name),
      typ: typ |> Typ.fresh,
      id: Id.invalid,
      custom_statics: None,
      known: Known.nothing,
    })
  | Fn(name, { arg, ret, custom_statics, _ }) =>
    Ctx.VarEntry({
      name: TyVar.of_written(BuiltinFun.to_string(name)),
      typ: Fresh.Typ.arrow(Typ.fresh(arg), Typ.fresh(ret)),
      id: Id.invalid,
      custom_statics,
      known: Known.nothing,
    })
  | HazelFn({ name, arg, ret, _ }) =>
    Ctx.VarEntry({
      name: TyVar.of_written(name),
      typ: Fresh.Typ.arrow(Typ.fresh(arg), Typ.fresh(ret)),
      id: Id.invalid,
      custom_statics: None,
      known: Known.nothing,
    });

/* Library terms are built once per process by Fresh, so their ids carry
   Id.mk's per-process random bits: a call inside a library function (map
   calling its callback, say) made a frame with a different id in every
   evaluator worker, and a focus or pin through it stopped matching after a
   worker restart. Re-id each term from its name and node order instead:
   the same ids in every process, and v5 so disjoint from Id.mk's v4 ones. */
let with_stable_ids = (name: string, imp: Exp.t): Exp.t => {
  let count = ref(0);
  let stable = (ann: IdTagged.IdTag.t): IdTagged.IdTag.t => {
    ...ann,
    ids:
      List.map(
        ~f=
          _ => {
            incr(count);
            Id.mk_str("builtin " ++ name ++ " " ++ string_of_int(count^));
          },
        ann.ids,
      ),
  };
  let f
      :
          'a.
          (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) =>
          IdTagged.t('a)
         =
      (continue, term) =>
    {
      ...term,
      annotation: stable(term.annotation),
    }
    |> continue;
  Exp.map_term(
    ~f_exp=f,
    ~f_pat=f,
    ~f_typ=f,
    ~f_tpat=f,
    ~f_rul=f,
    ~f_label=f,
    ~f_eq=stable,
    imp,
  );
};

let hazel_fn_term =
    (~closure: option(Environment.t(Exp.t)), { name, imp, _ }: hazel_fn)
    : Exp.t =>
  with_stable_ids(
    name,
    Fresh.(Exp.fix_f(Pat.var(imp.self), imp.body, closure)),
  );

let imp_of_builtin: builtin => (string, TermBase.exp_t) =
  fun
  | Const({ name, imp, _ }) => (name, with_stable_ids(name, imp))
  /* It is not elaborated, and nothing casts its argument or its result, as those
     of an Fn. A call casts an argument that has not the type of the parameter;
     what the body makes is of the declared type by itself. A cast around it
     would say nothing of either, and take steps at every call. */
  | HazelFn(f) => (f.name, hazel_fn_term(~closure=None, f))
  | Fn(f, _) => {
      let name = BuiltinFun.to_string(f);
      (name, with_stable_ids(name, Fresh.Exp.builtin_fun(f)));
    };

let name_of_builtin: builtin => string =
  fun
  | Const({ name, _ })
  | HazelFn({ name, _ }) => name
  | Fn(name, _) => BuiltinFun.to_string(name);

exception BuiltinAlreadyDefined(Var.t);

// Like VarMap.extend but it fails if the name is already bound
let extend = (map: VarMap.t_(builtin), builtin: builtin): VarMap.t_(builtin) => {
  let name = name_of_builtin(builtin);
  if (VarMap.contains(map, name)) {
    raise(BuiltinAlreadyDefined(name));
  } else {
    VarMap.extend(map, (name, builtin));
  };
};

let to_map: list(builtin) => VarMap.t_(builtin) =
  List.fold_left(~f=extend, ~init=VarMap.empty);

let (let-unbox) = ((request, v), f) =>
  switch (Unboxing.unbox(request, v)) {
  | IndetMatch
  | DoesNotMatch => None
  | Matches(n) => f(n)
  };

[@warning "-8"]
// let-unbox guarantees that the tuple will have length 2
let binary = (f: (DHExp.t, DHExp.t) => option(DHExp.t), d: DHExp.t) => {
  let-unbox [d1, d2] = (Tuple(2), d);
  f(d1, d2);
};

[@warning "-8"]
// let-unbox guarantees that the tuple will have length 3int
let ternary = (f: (DHExp.t, DHExp.t, DHExp.t) => option(DHExp.t), d: DHExp.t) => {
  let-unbox [d1, d2, d3] = (Tuple(3), d);
  f(d1, d2, d3);
};

let float_op = (fn, d) => {
  let-unbox f = (Atom(Float), d);
  Some(Fresh.Exp.float(fn(f)));
};

let of_atom_builtin = (b: Atom.builtin): fn => {
  switch (b) {
  | OneFun(k1, k2, f) => {
      arg: Atom(k1 |> Atom.cls_of_kind),
      ret: Atom(k2 |> Atom.cls_of_kind),
      imp: (d: DHExp.t) => {
        let-unbox x = (Atom(k1), d);
        switch (f(x)) {
        | Ok(x) => Some(Atom(Atom.repack(k2, x)) |> Exp.fresh)
        | Error(_) => None
        };
      },
      custom_statics: None,
    }
  | TwoFun(k1, k2, k3, f) => {
      arg:
        Prod([
          Unlabeled(Atom(k1 |> Atom.cls_of_kind) |> Typ.fresh),
          Unlabeled(Atom(k2 |> Atom.cls_of_kind) |> Typ.fresh),
        ]),
      ret: Atom(k3 |> Atom.cls_of_kind),
      imp:
        [@warning "-8"]
        (
          (d: DHExp.t) => {
            let-unbox [x, y] = (Tuple(2), d);
            let-unbox x = (Atom(k1), x);
            let-unbox y = (Atom(k2), y);
            switch (f(x, y)) {
            | Ok(x) => Some(Atom(Atom.repack(k3, x)) |> Exp.fresh)
            | Error(_) => None
            };
          }
        ),
      custom_statics: None,
    }
  };
};

/* The mod builtin for one class. Its DivideByZero hole holds the whole
   call. */
let mod_fn = (cls: Atom.num_cls): fn => {
  let atom = Atom.cls_of_num_cls(cls);
  switch (Atom.mod_of_cls(cls)) {
  | Mod(kind, rem) => {
      arg:
        Prod([
          Unlabeled(Atom(atom) |> Typ.fresh),
          Unlabeled(Atom(atom) |> Typ.fresh),
        ]),
      ret: Atom(atom),
      imp:
        binary((d1, d2) => {
          let-unbox m = (Atom(kind), d1);
          let-unbox n = (Atom(kind), d2);
          Some(
            switch (rem(m, n)) {
            | Ok(r) => Atom(Atom.repack(kind, r)) |> Exp.fresh
            | Error(err) =>
              Fresh.Exp.(
                dynamic_error_hole(
                  ap(Forward, builtin_fun(Mod(cls)), tuple([d1, d2])),
                  err,
                )
              )
            },
          );
        }),
      custom_statics: None,
    }
  };
};

let constructor_type = ty => {
  let variants = Typ.get_sum_constructors(Ctx.empty, ty) |> Option.value_exn;
  name =>
    Option.map(
      ConstructorMap.get_entry(name, variants),
      ~f=
        fun
        | None => ty
        | Some(arg) => Fresh.Typ.arrow(arg, ty),
    );
};
