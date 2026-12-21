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
type hazel_fn = {
  name: string,
  arg: Typ.term,
  ret: Typ.term,
  str: string,
  imp: Exp.t,
};

[@deriving (show({ with_path: false }), sexp)]
type builtin =
  | Const(const)
  | Fn(BuiltinFun.t, fn)
  | HazelFn(hazel_fn);

module Fresh = IdTagged.FreshGrammar;

let const_builtin = x => Const(x);
let hazel_fn_builtin = x => HazelFn(x);

let ctx_entry_of_builtin: builtin => Ctx.entry =
  fun
  | Const({ name, typ, _ }) =>
    Ctx.VarEntry({
      name,
      typ: typ |> Typ.fresh,
      id: Id.invalid,
      custom_statics: None,
    })
  | Fn(name, { arg, ret, custom_statics, _ }) =>
    Ctx.VarEntry({
      name: BuiltinFun.to_string(name),
      typ: Fresh.Typ.arrow(Typ.fresh(arg), Typ.fresh(ret)),
      id: Id.invalid,
      custom_statics,
    })
  | HazelFn({ name, arg, ret, _ }) =>
    Ctx.VarEntry({
      name,
      typ: Fresh.Typ.arrow(Typ.fresh(arg), Typ.fresh(ret)),
      id: Id.invalid,
      custom_statics: None,
    });

let imp_of_builtin: builtin => (string, TermBase.exp_t) =
  fun
  | Const({ name, imp, _ }) => (name, imp)
  | HazelFn({ name, imp, _ }) => (name, imp)
  | Fn(name, _) => (
      BuiltinFun.to_string(name),
      Fresh.Exp.builtin_fun(name),
    );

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
          Atom(k1 |> Atom.cls_of_kind) |> Typ.fresh,
          Atom(k2 |> Atom.cls_of_kind) |> Typ.fresh,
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
      arg: Prod([Atom(atom) |> Typ.fresh, Atom(atom) |> Typ.fresh]),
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
