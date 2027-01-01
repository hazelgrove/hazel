open Language;
open Test_Statics_Prelude;

/* In an error-free program of hole-free types, an entry agrees with the
   same entry after one unrolling. Only an isolated deferred slot has a hole
   as its head. Normalization preserves the type and a second pass leaves
   it unchanged.

   An alias needs its own entries exactly when finding its head demands
   them. Each circle of entries that need one another's heads has one
   mark on the circle.

   The kinds that statics records of the types in a program (Info.typ_kind).

   A random program declares types and annotates holes with them. Each type is
   generated for a kind, so what kind statics should find comes from how the
   type was made, and not from another reading of the rules for kinds. With
   [wild], parts of any kind stand anywhere, applications take any number of
   arguments, and names may be unbound, or be a recursive type's own where that
   says nothing.

   Generated: declarations with several parameters, recursive ones too, modules
   of such definitions, `rec`, `abs` and `poly`, applications in full, with
   deferred slots, and curried, sums, records, and entries of modules and of
   records, extensions of tuple types and signatures. In wild programs a
   label can repeat. Not generated: the types of proofs. */

type member =
  | ValueMember
  | TypeMember(list(string), option(ty))
  | Submodule
and ty =
  | Int
  | Var(string)
  | List(ty)
  | Arrow(ty, ty)
  | Tuple(ty, ty)
  | Record(list((string, ty)))
  | Sum(list(ty))
  | Parens(ty)
  | Poly(list(string), ty)
  | Abs(list(string), ty)
  | Rec(string, ty)
  /* None for a deferred slot */
  | Ap(ty, list(option(ty)))
  | ModuleEntry(string, string)
  | Entry(ty, string)
  | Extend(ty, ty)
  | Signature(member, ty);

type decl = {
  name: string,
  params: list(string),
  def: ty,
  /* What the declaration was made for. */
  kind: TypKind.t,
};

type item =
  | Alias(decl)
  | Module(string, list(decl))
  /* `let x : … = ? in` */
  | Annotation(ty)
  /* `let y : … = x in` */
  | Use(ty);

/* The types a type is made of, each with whether a proper type must stand there,
   whatever is around, and with the type that has another in its place. */
let parts = (t: ty): list((bool, ty, ty => ty)) => {
  let entries = (ts, make) =>
    List.mapi(ts, ~f=(i, (_, t)) =>
      (
        true,
        t,
        t' =>
          make(
            List.mapi(ts, ~f=(j, (l, t)) => (l, Int.equal(i, j) ? t' : t)),
          ),
      )
    );
  switch (t) {
  | Int
  | Var(_) => []
  | List(t) => [(true, t, (t => List(t)))]
  | Arrow(t1, t2) => [
      (true, t1, (t1 => Arrow(t1, t2))),
      (true, t2, (t2 => Arrow(t1, t2))),
    ]
  | Tuple(t1, t2) => [
      (true, t1, (t1 => Tuple(t1, t2))),
      (true, t2, (t2 => Tuple(t1, t2))),
    ]
  | Record(ts) => entries(ts, ts => Record(ts))
  | Sum(ts) =>
    entries(List.map(ts, ~f=t => ((), t)), ts => Sum(List.map(ts, ~f=snd)))
  | Parens(t) => [(false, t, (t => Parens(t)))]
  | Poly(xs, t) => [(true, t, (t => Poly(xs, t)))]
  | Abs(xs, t) => [(false, t, (t => Abs(xs, t)))]
  | Rec(x, t) => [(false, t, (t => Rec(x, t)))]
  | Ap(fn, slots) => [
      (false, fn, (fn => Ap(fn, slots))),
      ...List.filter_mapi(slots, ~f=(i, slot) =>
           Option.map(slot, ~f=t =>
             (
               true,
               t,
               (
                 t' =>
                   Ap(
                     fn,
                     List.mapi(slots, ~f=(j, slot) =>
                       Int.equal(i, j) ? Some(t') : slot
                     ),
                   )
               ),
             )
           )
         ),
    ]
  | Extend(a, b) => [
      (true, a, (a => Extend(a, b))),
      (true, b, (b => Extend(a, b))),
    ]
  | Signature(TypeMember(params, later), t) => [
      (false, t, (t => Signature(TypeMember(params, later), t))),
      ...Option.to_list(later)
         |> List.map(~f=ty =>
              (
                true,
                ty,
                (ty => Signature(TypeMember(params, Some(ty)), t)),
              )
            ),
    ]
  | Signature((ValueMember | Submodule) as member, t) => [
      (true, t, (t => Signature(member, t))),
    ]
  | Entry(Record(ts), l) => entries(ts, ts => Entry(Record(ts), l))
  | Entry(Rec(x, Record(ts)), l) =>
    entries(ts, ts => Entry(Rec(x, Record(ts)), l))
  | Entry(_)
  | ModuleEntry(_) => []
  };
};

module Print = {
  let commas = String.concat(~sep=", ");

  let parameters = xs => List.is_empty(xs) ? "" : "(" ++ commas(xs) ++ ")";

  let rec typ =
    fun
    | Int => "Int"
    | Var(x) => x
    | List(t) => "[" ++ typ(t) ++ "]"
    | Arrow(t1, t2) => "(" ++ typ(t1) ++ " -> " ++ typ(t2) ++ ")"
    | Tuple(t1, t2) => "(" ++ typ(t1) ++ ", " ++ typ(t2) ++ ")"
    | Record(ts) =>
      "(" ++ commas(List.map(ts, ~f=((l, t)) => l ++ "=" ++ typ(t))) ++ ")"
    | Sum(ts) =>
      "("
      ++ String.concat(
           ~sep=" ",
           List.mapi(ts, ~f=(i, t) =>
             "+ C" ++ string_of_int(i) ++ "(" ++ typ(t) ++ ")"
           ),
         )
      ++ ")"
    | Parens(t) => "(" ++ typ(t) ++ ")"
    | Poly(xs, t) => "(poly " ++ commas(xs) ++ " -> " ++ typ(t) ++ ")"
    | Abs(xs, t) => "(abs " ++ commas(xs) ++ " -> " ++ typ(t) ++ ")"
    | Rec(x, t) => "(rec " ++ x ++ " -> " ++ typ(t) ++ ")"
    | Ap(t, slots) =>
      typ(t)
      ++ "("
      ++ commas(List.map(slots, ~f=Option.value_map(~default="_", ~f=typ)))
      ++ ")"
    | Extend(a, b) => "(" ++ typ(a) ++ " ... " ++ typ(b) ++ ")"
    | Signature(member, t) => {
        let item =
          switch (member) {
          | ValueMember => "let x : " ++ typ(t)
          | TypeMember(params, later) =>
            "type Z"
            ++ parameters(params)
            ++ " = "
            ++ typ(t)
            ++ Option.value_map(later, ~default="", ~f=t =>
                 "; let x : " ++ typ(t)
               )
          | Submodule => "module M : " ++ typ(t)
          };
        "{ " ++ item ++ " }";
      }
    | ModuleEntry(m, l) => m ++ "." ++ l
    | Entry(t, l) => typ(t) ++ ".." ++ l;

  let decl = ({ name, params, def, _ }) =>
    "type " ++ name ++ parameters(params) ++ " = " ++ typ(def);

  let item =
    fun
    | Alias(d) => decl(d) ++ " in"
    | Module(m, ds) =>
      "module "
      ++ m
      ++ " = { "
      ++ String.concat(~sep="; ", List.map(ds, ~f=decl))
      ++ " } in"
    | Annotation(t) => "let x : " ++ typ(t) ++ " = ? in"
    | Use(t) => "let y : " ++ typ(t) ++ " = x in";

  let program = items =>
    String.concat(~sep="\n", List.map(items, ~f=item) @ ["0"]);
};

module Gen = {
  open QCheck.Gen;

  type env = {
    wild: bool,
    counter: ref(int),
    /* The names in scope, newest first. */
    types: list((string, TypKind.t)),
    /* The names of the recursive types around, which say what their kind is
       only inside a former of proper types. */
    own: list((string, TypKind.t)),
    entries: list((ty, TypKind.t)),
  };

  let hide = (x, names) =>
    List.filter(names, ~f=((y, _)) => !String.equal(x, y));
  let bind = (x, kind, env) => {
    ...env,
    types: [(x, kind), ...hide(x, env.types)],
    own: hide(x, env.own),
  };
  let bind_own = (x, kind, env) =>
    env.wild
      ? bind(x, kind, env)
      : {
        ...env,
        types: hide(x, env.types),
        own: [(x, kind), ...hide(x, env.own)],
      };
  let guarded = env => {
    ...env,
    types: env.own @ env.types,
    own: [],
  };

  let one_in = (n, rs) => int_bound(n - 1, rs) == 0;

  /* From a few names, so that some shadow others, or a new one. */
  let name = (~pool, ~fresh, env, rs) =>
    if (bool(rs)) {
      oneof_list(pool, rs);
    } else {
      incr(env.counter);
      fresh ++ string_of_int(env.counter^);
    };
  let params = (n, rs) => {
    let names =
      List.init(max(3, n), ~f=i => String.make(1, "abcdefghijklmnop".[i]));
    List.take(shuffle_list(names, rs), n);
  };
  let proper = List.map(~f=_ => TypKind.Type);

  let kind = (rs): TypKind.t => {
    let arity = rs => 1 + int_bound(1, rs);
    let arrow = (n, result): TypKind.t =>
      Arrow(List.init(n, ~f=_ => TypKind.Type), result);
    switch (int_bound(5, rs)) {
    | 0
    | 1
    | 2 => Type
    | 3
    | 4 => arrow(arity(rs), Type)
    | _ => arrow(arity(rs), arrow(arity(rs), Type))
    };
  };

  /* u and v do not capture a generated name of t. The recursive
     mention and the later use both require the declared arity. */
  let family = (t, rs) => {
    let ps = List.take(["u", "v"], 1 + int_bound(1, rs));
    let call = arg => Ap(Var("Z"), List.map(ps, ~f=x => Some(arg(x))));
    Signature(
      TypeMember(ps, Some(call(_ => Int))),
      Tuple(t, List(call(x => Var(x)))),
    );
  };
  let signature = (t, rs) =>
    switch (int_bound(3, rs)) {
    | 0 => Signature(ValueMember, t)
    | 1 => Signature(Submodule, t)
    | 2 => Signature(TypeMember([], None), t)
    | _ => family(t, rs)
    };

  /* A field that selects a sibling. Self is fresh for generated names. */
  let recursive_entry = (terminal, rs) => {
    let self = Var("Self");
    let next = Entry(self, "x");
    let field = bool(rs) ? next : Entry(Record([("z", next)]), "z");
    let body = Record([("x", terminal), ("y", field)]);
    Entry(Rec("Self", body), "y");
  };

  let rec typ = (env, k: TypKind.t, fuel, rs): ty => {
    let k = env.wild && one_in(8, rs) ? kind(rs) : k;
    let fuel = fuel - 1;
    let part = (env, rs) => typ(guarded(env), Type, fuel / 2, rs);
    let names =
      List.filter_map(env.types, ~f=((x, k')) =>
        TypKind.equal(k, k') ? Some(return(Var(x))) : None
      )
      @ List.filter_map(env.entries, ~f=((t, k')) =>
          TypKind.equal(k, k') ? Some(return(t)) : None
        );
    let unbound = env.wild ? [return(Var("Unbound"))] : [];
    let under = (xs, env) =>
      List.fold(xs, ~init=env, ~f=(env, x) => bind(x, Type, env));
    let leaves =
      switch (k) {
      | Arrow(ks, result) => [
          (
            rs => {
              let xs = params(List.length(ks), rs);
              Abs(xs, typ(under(xs, env), result, fuel, rs));
            }
          ),
        ]
      | Type
      | Unknown => [return(Int)]
      };
    /* An argument can be what the application stands for, and then the
       recursive type itself, so it is not guarded. */
    let arguments = (n, rs) => {
      let n = env.wild && one_in(8, rs) ? n + 1 : n;
      List.init(n, ~f=_ => Some(typ(env, Type, fuel / 2, rs)));
    };
    let applied = rs => {
      let n = 1 + int_bound(1, rs);
      let callee =
        typ(env, Arrow(proper(List.init(n, ~f=Fn.id)), k), fuel, rs);
      Ap(callee, arguments(n, rs));
    };
    let deferring = (ks, result, rs) => {
      let supplied = arguments(int_bound(1, rs), rs);
      let callee_kind: TypKind.t = Arrow(ks @ proper(supplied), result);
      let callee = typ(env, callee_kind, fuel, rs);
      Ap(callee, shuffle_list(List.map(ks, ~f=_ => None) @ supplied, rs));
    };
    let recursive = rs => {
      let x = name(~pool=["R", "S"], ~fresh="R", env, rs);
      Rec(x, typ(bind_own(x, k, env), k, fuel, rs));
    };
    /* And so can an entry. */
    let fields = (part, rs) => {
      let first = env.wild && one_in(3, rs) ? "y" : "x";
      Record([(first, part(rs)), ("y", part(rs))]);
    };
    let entry = rs => {
      let part = rs => typ(env, Type, fuel / 2, rs);
      bool(rs)
        ? recursive_entry(part(rs), rs) : Entry(fields(part, rs), "y");
    };
    let forms =
      switch (k) {
      | Arrow(ks, result) => [deferring(ks, result)]
      | Type
      | Unknown => [
          (rs => List(part(env, rs))),
          (rs => Arrow(part(env, rs), part(env, rs))),
          (rs => Tuple(part(env, rs), part(env, rs))),
          fields(part(env)),
          (
            rs => Sum(List.init(1 + int_bound(1, rs), ~f=_ => part(env, rs)))
          ),
          (
            rs => {
              let xs = params(1 + int_bound(1, rs), rs);
              Poly(xs, part(under(xs, guarded(env)), rs));
            }
          ),
          entry,
          (
            rs =>
              Extend(
                Record([("x", part(env, rs))]),
                Record([("y", part(env, rs))]),
              )
          ),
          (rs => signature(part(env, rs), rs)),
        ]
      };
    let common = [
      applied,
      applied,
      recursive,
      rs => Parens(typ(env, k, fuel, rs)),
    ];
    /* A name half the time, if one has the kind. */
    if (!List.is_empty(names) && (fuel <= 0 || bool(rs))) {
      oneof(names, rs);
    } else {
      oneof(
        fuel <= 0 ? leaves @ unbound : leaves @ unbound @ forms @ common,
        rs,
      );
    };
  };

  /* A loop at the name itself, as in type T = abs a -> T, is marked
     there and reads ?. A parameter list has its own mark, leaving the
     name its written kind. An inner rec R -> R has its own binder too. */
  let loop = (name, rs): decl => {
    let (params, abs) = (
      params(int_bound(2, rs), rs),
      params(int_bound(2, rs), rs),
    );
    let under = t => List.is_empty(abs) ? t : Abs(abs, t);
    let arrows = (xs, kind) => TypKind.arrows(proper(xs), kind);
    /* A bare V = V re-exports the preceding V. In that case put
       the loop under its own recursive binder. */
    let direct = bool(rs) && !(List.is_empty(params) && List.is_empty(abs));
    {
      name,
      params,
      def: direct ? under(Var(name)) : Rec("R", under(Var("R"))),
      kind:
        direct && List.is_empty(params)
          ? Unknown : arrows(params, arrows(abs, Unknown)),
    };
  };

  /* The declaration, and the scope after it. No type is made for a kind that is
     not known, so nothing uses a loop. */
  let decl = (~pool, env, rs): (decl, env) =>
    if (!env.wild && one_in(8, rs)) {
      let d = loop(name(~pool, ~fresh="N", env, rs), rs);
      (d, bind(d.name, d.kind, env));
    } else {
      let result = kind(rs);
      let params = params(int_bound(2, rs), rs);
      let kind = TypKind.arrows(proper(params), result);
      let name = name(~pool, ~fresh="N", env, rs);
      let inside =
        List.fold(params, ~init=bind_own(name, kind, env), ~f=(env, x) =>
          bind(x, Type, env)
        );
      let def = typ(inside, result, 2 + int_bound(6, rs), rs);
      (
        {
          name,
          params,
          def,
          kind,
        },
        bind(name, kind, env),
      );
    };

  let item = (env, rs): (item, env) =>
    switch (int_bound(4, rs)) {
    | 0
    | 1 =>
      let (d, env) = decl(~pool=["T", "U", "V"], env, rs);
      (Alias(d), env);
    | 2
    | 3 => (Annotation(typ(env, Type, 2 + int_bound(8, rs), rs)), env)
    | _ =>
      incr(env.counter);
      let m = "M" ++ string_of_int(env.counter^);
      /* Its names are new: a module does not keep a name apart from those it
         shadows (#2732). */
      let (_, ds) =
        List.fold(
          List.init(1 + int_bound(1, rs), ~f=Fn.id),
          ~init=(env, []),
          ~f=((inside, ds), _) => {
            incr(env.counter);
            let pool = ["N" ++ string_of_int(env.counter^)];
            let (d, inside) = decl(~pool, inside, rs);
            (inside, [d, ...ds]);
          },
        );
      /* The kind is fixed by the head even through a growing cycle. */
      let ds =
        if (one_in(3, rs)) {
          let family = (name, other) => {
            name,
            params: ["a"],
            def:
              Tuple(
                Var("a"),
                List(Ap(Var(other), [Some(List(Var("a")))])),
              ),
            kind: TypKind.arrows([Type], Type),
          };
          [family("Even", "Odd"), family("Odd", "Even"), ...ds];
        } else {
          ds;
        };
      let entries = List.map(ds, ~f=d => (ModuleEntry(m, d.name), d.kind));
      (
        Module(m, List.rev(ds)),
        {
          ...env,
          entries: entries @ env.entries,
        },
      );
    };

  let empty = wild => {
    wild,
    counter: ref(0),
    types: [],
    own: [],
    entries: [],
  };

  /* Name a definition locally or take it out of a module. */
  let named = (d, m, from_module) =>
    from_module
      ? (Module(m, [d]), ModuleEntry(m, d.name))
      : (Alias(d), Var(d.name));

  /* Each choice preserves the given closed type, so a client can compare
     programs without asking normalization what their types mean. */
  type spelling =
    | AliasName
    | Application
    | Member
    | Field
    | Extension
    | RecursiveEntry;

  let spell = (form, index, t, rs) => {
    let suffix = string_of_int(index);
    let name = "T" ++ suffix;
    let bind = (def, in_module) => {
      let (item, ref_) =
        named(
          {
            name,
            params: [],
            def,
            kind: Type,
          },
          "M" ++ suffix,
          in_module,
        );
      ([item], ref_);
    };
    switch (form) {
    | AliasName => bind(t, false)
    | Member => bind(t, true)
    | Application => ([], Ap(Abs(["u"], Var("u")), [Some(t)]))
    | Field =>
      let (items, a) = bind(Record([("a", t)]), false);
      (items, Entry(a, "a"));
    | Extension =>
      let extended = Extend(Record([("a", Int)]), Record([("b", t)]));
      ([], Entry(extended, "b"));
    | RecursiveEntry => ([], recursive_entry(t, rs))
    };
  };

  /* Draw a recursive operand and an entry of it. A guarded reference can
     return to that very entry. Exercise both written and named binders. */
  let entry_program = rs => {
    let terminal = typ(empty(false), Type, int_range(0, 4, rs), rs);
    if (bool(rs)) {
      /* The definition may project from another recursive type. */
      let x = bool(rs) ? terminal : recursive_entry(terminal, rs);
      [Annotation(recursive_entry(x, rs))];
    } else {
      let family = bool(rs);
      let apply = (t, arg) => family ? Ap(t, [Some(arg)]) : t;
      let self = apply(Var("A"), Var("t"));
      let x = family ? Var("t") : terminal;
      let next = Entry(self, "x");
      let (x, y) =
        if (one_in(4, rs)) {
          /* The extension needs x while A is abstract. A projection
             through another recursive type can hide this dependency. */
          let operand =
            bool(rs) ? recursive_entry(next, rs) : Rec("S", next);
          let extended = Extend(operand, Record([("other", Int)]));
          (Record([("value", x)]), Entry(extended, "value"));
        } else {
          (
            x,
            oneof_list(
              [next, List(next), Tuple(next, Entry(self, "y"))],
              rs,
            ),
          );
        };
      let def =
        bool(rs)
          ? Record([("x", x), ("y", y)])
          : Extend(Record([("x", x)]), Record([("y", y)]));
      let params = family ? ["t"] : [];
      let kind = family ? TypKind.arrows([Type], Type) : TypKind.Type;
      let d = {
        name: "A",
        params,
        def,
        kind,
      };
      let (decl, operand) = named(d, "M", !bool(rs));
      let t = apply(operand, terminal);
      [decl, Annotation(Entry(t, "x")), Annotation(Entry(t, "y"))];
    };
  };

  /* The selected field can depend on an outer name while its sibling
     refers back to the record. */
  let nested_entry = (own, label, rs) => {
    let other = bool(rs) ? Var("R") : Entry(Var("R"), "b");
    let b =
      Record([("c", own), ("e", other), ("f", Record([("d", Int)]))]);
    Entry(Entry(Rec("R", Record([("b", b)])), "b"), label);
  };

  /* Exercise an earlier binding at its declared kind, including
     parameterized exports whose kind comes from a projection. */
  let short_program = (~wild, rs) => {
    let env = empty(wild);
    let t = typ(env, Type, 2 + int_bound(4, rs), rs);
    let ill: ty = Abs(["u"], t);
    switch (int_bound(8, rs)) {
    | 0 when wild => [Annotation(List(ill))]
    | 1 when wild => [Annotation(Arrow(Int, ill))]
    | 2 when wild => [Annotation(Tuple(ill, Int))]
    | 3
    | 8 when wild => [Annotation(Sum([ill]))]
    | 4 => [Annotation(family(t, rs))]
    | (5 | 6 | 7) as choice =>
      let (d, _) = decl(~pool=["T"], env, rs);
      let (first, fn): (item, ty) =
        choice == 5
          ? (Alias(d), Var(d.name))
          : (Module("M", [d]), ModuleEntry("M", d.name));
      let rec use = (fn: ty, kind: TypKind.t) =>
        switch (kind) {
        | Arrow(ks, result) =>
          use(Ap(fn, List.map(ks, ~f=_ => Some(Int))), result)
        | Type => [Annotation(fn)]
        | Unknown => [] /* The kind of a loop is not known. */
        };
      [first, ...use(fn, d.kind)];
    | _ => [Annotation(t)]
    };
  };

  let program = (~wild, rs): list(item) => {
    let env = empty(wild);
    let rec go = (n, env) =>
      if (n == 0) {
        [];
      } else {
        let (item, env) = item(env, rs);
        [item, ...go(n - 1, env)];
      };
    go(2 + int_bound(3, rs), env);
  };
};

/* A part that is a proper type becomes `Int`, which keeps every kind, and the
   last item goes. */
module Shrink = {
  open QCheck.Iter;

  let rec typ = (t: ty): QCheck.Iter.t(ty) => {
    let simpler =
      switch (t) {
      | Int
      | Var(_)
      /* These can have any kind. */
      | Abs(_)
      | Rec(_)
      | Ap(_)
      | ModuleEntry(_)
      | Entry(_) => empty
      | Parens(t) => return(t)
      | List(_)
      | Arrow(_)
      | Tuple(_)
      | Record(_)
      | Sum(_)
      | Extend(_)
      | Signature(_)
      | Poly(_) => return(Int)
      };
    List.fold(parts(t), ~init=simpler, ~f=(simpler, (is_proper, t, put)) =>
      simpler <+> ((is_proper ? proper(t) : typ(t)) >|= put)
    );
  }
  /* One in a place for a proper type. */
  and proper = t =>
    switch (t) {
    | Int => empty
    /* Any other can be `Int` there. */
    | _ => return(Int) <+> typ(t)
    };

  let decl = d =>
    typ(d.def)
    >|= (
      def => {
        ...d,
        def,
      }
    );
  let item =
    fun
    | Alias(d) => decl(d) >|= (d => Alias(d))
    | Module(m, ds) =>
      QCheck.Shrink.list_elems(decl, ds) >|= (ds => Module(m, ds))
    | Annotation(t) => proper(t) >|= (t => Annotation(t))
    | Use(t) => proper(t) >|= (t => Use(t));

  let program = items =>
    (
      switch (items) {
      | [] => empty
      | [_, ..._] => return(List.drop_last_exn(items))
      }
    )
    <+> QCheck.Shrink.list_elems(item, items);
};

let arb_program = gen =>
  QCheck.make(gen, ~print=Print.program, ~shrink=Shrink.program);

/* The entries of one type A, each made of others. */
module Entries = {
  type entry =
    | Given
    /* Another entry: what its head is, that of this one is. */
    | Same(int)
    /* Lists of entries: it has a head, whatever these are. */
    | Lists(list(int));
  type t = {
    entries: list(entry),
    /* With a parameter, which grows from each entry to the next. */
    family: bool,
    extends: bool,
  };

  /* In a random order, chains of entries that are each the next one. A chain
     goes on for any length, and ends with a type, with lists, or, for a circle,
     by coming back to its start or any other entry before it. */
  let gen = (~circles, ~most, rs) => {
    open QCheck.Gen;
    let n = int_range(1, most, rs);
    let order = shuffle_list(List.init(n, ~f=Fn.id), rs);
    let at = List.nth_exn(order);
    let mean = int_range(1, n, rs);
    let any = map(at, int_bound(n - 1));
    let end_ = (start, k) =>
      switch (int_bound(circles ? 3 : 1, rs)) {
      | 0 => Given
      | 1 => Lists(list_size(int_range(1, 3), any, rs))
      | 2 => Same(at(start))
      | _ => Same(at(int_bound(k, rs)))
      };
    let rec from = (start, k) =>
      if (k == n) {
        [];
      } else if (k == n - 1 || int_bound(mean - 1, rs) == 0) {
        [(at(k), end_(start, k)), ...from(k + 1, k + 1)];
      } else {
        [(at(k), Same(at(k + 1))), ...from(start, k + 1)];
      };
    {
      entries:
        from(0, 0)
        |> List.sort(~compare=((i, _), (j, _)) => Int.compare(i, j))
        |> List.map(~f=snd),
      family: bool(rs),
      extends: bool(rs),
    };
  };

  let label = i => "x" ++ Int.to_string(i);
  let at = ({ family, _ }, self, arg) =>
    family ? Ap(self, [Some(arg)]) : self;

  /* Give the definition a name and parameter, or their replacements for
     writing out an unrolling. */
  let body =
      (~via=Fn.id, ~grow=false, { entries, extends, _ } as t, self, arg) => {
    let next = at(t, self, grow ? List(arg) : arg);
    /* Adding an unrelated field leaves all the chosen entries intact. */
    let next =
      grow && extends ? Extend(next, Record([("other", arg)])) : next;
    let ty =
      fun
      | Given => arg
      | Same(j) => via(Entry(at(t, self, List(arg)), label(j)))
      | Lists(js) =>
        List.map(js, ~f=j => List(via(Entry(next, label(j)))))
        |> List.reduce_exn(~f=(t1, t2) => Tuple(t1, t2));
    let fields =
      List.mapi(entries, ~f=(i, entry) => (label(i), ty(entry)));
    switch (extends, fields) {
    | (true, [first, ...[_, ..._] as rest]) =>
      Extend(Record([first]), Record(rest))
    | (true, [] | [_])
    | (false, _) => Record(fields)
    };
  };

  let definition = (~via=?, ~grow=?, { family, _ } as t) =>
    Alias({
      name: "A",
      params: family ? ["t"] : [],
      def: body(~via?, ~grow?, t, Var("A"), family ? Var("t") : Int),
      kind: family ? TypKind.arrows([Type], Type) : Type,
    });

  /* A, and a use of each entry. */
  let uses = (decl, { entries, _ } as t): list(item) => [
    decl,
    ...List.mapi(entries, ~f=(i, _) =>
         Annotation(Entry(at(t, Var("A"), Int), label(i)))
       ),
  ];

  let program = t => uses(definition(t), t);

  /* The same graph, one type member per entry. A one-edge alias
     loop needs a second name here: a literal x = x re-exports x.
     This leaves the number of circles and all their uses unchanged. */
  let bridge = i => label(i) ++ "Again";
  let module_items = ({ entries, family, extends } as t) => {
    let arg = family ? Var("t") : Int;
    let make = (name, def): decl => {
      name,
      def,
      params: family ? ["t"] : [],
      kind: family ? TypKind.arrows([Type], Type) : Type,
    };
    List.concat_mapi(
      entries,
      ~f=(i, entry) => {
        let here = make(label(i));
        let get = (j, arg) => at(t, Var(label(j)), arg);
        switch (entry) {
        | Given => [here(arg)]
        /* Follow the same edge through a sibling field, or give a
           whole family a parameterless alias. */
        | Same(j) when extends => [
            here(Entry(at(t, Var(bridge(i)), arg), "link")),
            make(
              bridge(i),
              Record([("link", get(j, List(arg))), ("other", Int)]),
            ),
          ]
        | Same(j) when family => [
            {
              ...here(Var(bridge(i))),
              params: [],
            },
            make(bridge(i), get(j, List(arg))),
          ]
        | Same(j) when i == j => [
            here(at(t, Var(bridge(i)), List(arg))),
            make(bridge(i), get(i, arg)),
          ]
        | Same(j) => [here(get(j, List(arg)))]
        | Lists(js) => [
            here(
              List.map(js, ~f=j => List(get(j, arg)))
              |> List.reduce_exn(~f=(a, b) => Tuple(a, b)),
            ),
          ]
        };
      },
    );
  };

  /* The entries that finding the head of entry [i] comes to after it. */
  let on_the_way = ({ entries, _ }, i): list(int) => {
    let rec go = (seen, i) =>
      switch (List.nth_exn(entries, i)) {
      | Same(j) when !List.mem(seen, j, ~equal=Int.equal) =>
        go([j, ...seen], j)
      | Same(_)
      | Given
      | Lists(_) => seen
      };
    go([], i);
  };
  /* Each circle, as the entries on it. */
  let circles = ({ entries, _ } as t): list(list(int)) =>
    List.mapi(entries, ~f=(i, _) => (i, on_the_way(t, i)))
    |> List.filter_map(~f=((i, way)) =>
         List.mem(way, i, ~equal=Int.equal)
           ? Some(List.sort(way, ~compare=Int.compare)) : None
       )
    |> List.dedup_and_sort(~compare=List.compare(Int.compare));

  /* One of them becomes a type. */
  let shrink = ({ entries, _ } as t) =>
    QCheck.Iter.(
      of_list(List.mapi(entries, ~f=(i, _) => i))
      >>= (
        i =>
          switch (List.nth_exn(entries, i)) {
          | Given => empty
          | Same(_)
          | Lists(_) =>
            return({
              ...t,
              entries:
                List.mapi(entries, ~f=(j, entry) => i == j ? Given : entry),
            })
          }
      )
    );
  /* An application needs the head of its callee. A reference to
     an entry on a circle may thus be used as a callee without changing
     which entries need one another. */
  let circle_program = ((t, call)) => {
    let called = call ? List.map(List.concat(circles(t)), ~f=label) : [];
    let via = (edge: ty) =>
      switch (edge) {
      | Entry(_, name) when List.mem(called, name, ~equal=String.equal) =>
        Ap(edge, [Some(Int)])
      /* Only references to a circular entry may be called here. */
      | _ => edge
      };
    uses(definition(~via, t), t);
  };
  let members = entries => [Module("M", module_items(entries))];
  let arb = (~most) =>
    QCheck.make(
      QCheck.Gen.pair(gen(~circles=true, ~most), QCheck.Gen.bool),
      ~shrink=((t, call)) => QCheck.Iter.map(t => (t, call), shrink(t)),
      ~print=
        sample =>
          Print.program(circle_program(sample))
          ++ "\n"
          ++ Print.program(members(fst(sample))),
    );
};

let parse = items =>
  Test_Statics_ParameterizedTypes.parse_menhir_exp(Print.program(items));

let types_in = (m: Statics.Map.t): list(Info.typ) =>
  Id.Map.fold(m, ~init=[], ~f=(~key as _, ~data, infos) =>
    switch ((data: Info.t)) {
    | InfoTyp(info) => [info, ...infos]
    /* Only a type has a kind. */
    | _ => infos
    }
  );

let has_kind_mark = (info: Info.typ) =>
  List.exists(info.marks, ~f=(mark: Mark.t) =>
    switch (mark) {
    | TypKindMismatch(_)
    | TypParamApplyArityMismatch(_)
    | TypParamApplyNonArrowKind(_) => true
    /* No other mark is about kinds. */
    | _ => false
    }
  );

let says = (info: Info.typ, what) =>
  QCheck.Test.fail_reportf("%s: %s", Typ.pretty_print(info.user_term), what);

/* The kind recorded for the name of each declaration. The names of `rec` types,
   which begin with R or S, are left out. */
let recorded = (m: Statics.Map.t): list((string, TypKind.t)) =>
  Id.Map.fold(m, ~init=[], ~f=(~key as _, ~data, kinds) =>
    switch ((data: Info.t)) {
    | InfoTPat({
        user_term: { term: Var(_), _ },
        message: Some(TPatOk(TypeAlias({ name, kind }))),
        _,
      })
        when !List.mem(['R', 'S'], name.[0], ~equal=Char.equal) => [
        (name, kind),
        ...kinds,
      ]
    | InfoTPat({
        user_term: { term: Var(_), _ },
        marks: [TypOnlyItself(name)],
        _,
      }) => [
        (name, TypKind.Unknown),
        ...kinds,
      ]
    /* Only the names of declarations are sought. */
    | _ => kinds
    }
  );

let show_kinds = kinds =>
  List.map(kinds, ~f=((x, kind)) => x ++ " : " ++ TypKind.to_string(kind))
  |> List.sort(~compare=String.compare)
  |> String.concat(~sep="; ");

/* All generated member definitions have a proper result. Include
   members nested inside an annotation or another declaration. */
let rec member_kinds = (t: ty) => {
  let children =
    List.concat_map(parts(t), ~f=((_, t, _)) => member_kinds(t));
  switch (t) {
  | Signature(TypeMember(ps, _), _) => [
      ("Z", TypKind.of_param_count(List.length(ps))),
      ...children,
    ]
  /* No other type introduces an alias. */
  | _ => children
  };
};
let declared = d => [(d.name, d.kind), ...member_kinds(d.def)];

/* Kinds programs have holes in expressions only. Check the types at
   their own scopes, including the parts of every definition. */
let checked_types = items => {
  let m = statics(parse(items));
  QCheck.assume(List.is_empty(errors(m)));
  /* Constructor names have Info.typ for the inspector, but are not
     type variables. The sum and every argument are checked. */
  let types =
    List.filter(types_in(m), ~f=info =>
      switch (info.expects) {
      | ConstructorExpected(_)
      | VariantExpected(_) => false
      | TypeExpected
      | ProductExpected
      | ProjectionExpected
      | EntryExpected
      | AnyKindExpected => true
      }
    );
  QCheck.assume(!List.is_empty(types));
  types;
};

let judged = (info: Info.typ) => {
  /* Use the closed type. On the left of a projection a value name
     denotes its signature, not a free type variable. */
  let ty = Kinding.erase_kind_errors(~any_kind=true, info.ctx, info.ty);
  switch (info.expects) {
  | ProjectionExpected =>
    switch (Typ.path_sig(info.ctx, ty)) {
    | Some(items) => Typ.temp(Sig(Closed(items)))
    | None => ty
    }
  | _ => ty
  };
};

/* Among the nodes of a valid hole-free type, only a deferred slot read
   apart from its application has an unknown head. */
let no_silent_unknown = (info: Info.typ) => {
  let t = judged(info);
  let slot = TypDeferral.is_deferral(t);
  Bool.equal(Typ.has_unknown(Typ.head(info.ctx, t)), slot)
  && Bool.equal(Typ.is_unknown(info.ctx, t), slot)
  && !Typ.has_unknown(Typ.normalize(info.ctx, t))
  || says(info, "unexpected hole status in head, view or normal form");
};

/* A normal form is its own normal form. */
let normal_form_is_final = (info: Info.typ) => {
  let t = judged(info);
  let normal = Typ.normalize(info.ctx, t);
  Typ.fast_equal(Typ.normalize(info.ctx, normal), normal)
  || says(info, "has a normal form that is not final");
};

let same_type = (ctx, a, b) =>
  Typ.equal_up_to_aliases(ctx, a, b)
  && Typ.is_more_precise(ctx, a, b)
  && Typ.is_more_precise(ctx, b, a);

/* Normalization preserves the type, including under renamed binders. */
let normalization_preserves_type = (info: Info.typ) => {
  let t = judged(info);
  let normal = Typ.normalize(info.ctx, t);
  same_type(info.ctx, t, normal)
  || says(info, "changes type under normalization");
};

let recursive_arguments =
  Alcotest.test_case(
    "Arguments keep their places through deferral and abstraction", `Quick, () =>
    List.iter(
      [
        "type N5(a, b) = (poly c -> N5(Int, _)(Int)) in 0",
        "type F(a, b) = (a, [F(_, _)(Int, _)(Int)]) in 0",
        "type F(a, b) = (b, [(F(_, Int))(Int)]) in 0",
        "type F(a) = abs b -> (a, [F(_)(Int)(Int)]) in 0",
        "module M1 = { type N2(b) = (poly b, a -> (abs c, b -> N2)(Int, Int)(Int)) } in 0",
        "type F(t) = [(abs c -> F)(Bool)(Int)] in 0",
        "type F(t, u) = (t, [(abs x -> F(x, _))(Bool)(Int)]) in 0",
        "type F(t) = abs u -> (u, [(abs a, b -> F)(_, Int)(Bool)(Int)(u)]) in 0",
      ],
      ~f=src => {
        let m =
          statics(Test_Statics_ParameterizedTypes.parse_menhir_exp(src));
        Alcotest.(check(list(string)))(
          src,
          [],
          Test_Statics_AlphaRenaming.errors_in(m),
        );
        Alcotest.(check(bool))(
          src,
          true,
          List.for_all(types_in(m), ~f=normalization_preserves_type),
        );
      },
    )
  );

/* An entry of a recursive type is the entry of its head. */
let entry_is_entry_of_head = ((ctx, recursive, label)) => {
  let body = Typ.head(ctx, recursive);
  let entry = t => Typ.head(ctx, Typ.temp(ProdProjection(t, label)));
  let (a, b) = (entry(recursive), entry(body));
  same_type(ctx, a, b)
  || QCheck.Test.fail_reportf(
       "entry_is_entry_of_head: %s versus %s",
       Typ.pretty_print(a),
       Typ.pretty_print(b),
     );
};

/* An alias has the entry error if and only if its head needs itself. */
let alias_has_error_iff_head_needs_itself = ((depends, items)) =>
  List.equal(
    String.equal,
    Test_Statics_AlphaRenaming.errors(parse(items)),
    depends ? ["Type variable: TypWantProduct"] : [],
  );

let entries = {
  let with_entries = most =>
    QCheck.Gen.(
      oneof([
        Gen.entry_program,
        map(Entries.program, Entries.gen(~circles=false, ~most)),
      ])
    );
  let check = items => {
    let projections =
      List.filter_map(checked_types(items), ~f=info =>
        switch (Typ.written_term(judged(info))) {
        | ProdProjection(operand, l) =>
          Option.map(Typ.folded(info.ctx, operand), ~f=ty =>
            (info.ctx, ty, l)
          )
        /* Only projections can witness the law. */
        | _ => None
        }
      );
    QCheck.assume(!List.is_empty(projections));
    List.for_all(projections, ~f=entry_is_entry_of_head);
  };
  QuickAndSlow.law(
    ~quick=6,
    ~count=500,
    "entry_is_entry_of_head",
    ~slow_cases=arb_program(with_entries(12)),
    arb_program(with_entries(5)),
    check,
  )
  @ List.concat_map(
      [
        ("no_silent_unknown", no_silent_unknown, 12),
        ("normal_form_is_final", normal_form_is_final, 12),
        ("normalization_preserves_type", normalization_preserves_type, 6),
      ],
      ~f=((name, holds, quick)) =>
      QuickAndSlow.law(
        ~quick,
        ~count=500,
        name,
        ~slow_cases=
          arb_program(
            QCheck.Gen.oneof([with_entries(12), Gen.program(~wild=false)]),
          ),
        arb_program(
          QCheck.Gen.oneof([
            with_entries(5),
            Gen.short_program(~wild=false),
          ]),
        ),
        items =>
        List.for_all(checked_types(items), ~f=holds)
      )
    );
};

/* Finding the head needs A exactly when the selected field needs A. */
let alias_needs_itself = {
  let draw = rs => {
    open QCheck.Gen;
    let depends = bool(rs);
    let x: ty = Entry(Var("A"), "d");
    let c = bool(rs) ? x : Gen.recursive_entry(x, rs);
    let def = Gen.nested_entry(c, depends ? "c" : "f", rs);
    (
      depends,
      [
        Alias({
          name: "A",
          params: [],
          def,
          kind: Type,
        }),
      ],
    );
  };
  let cases =
    QCheck.make(draw, ~print=((_, items)) => Print.program(items));
  QuickAndSlow.law(
    ~quick=8,
    ~count=100,
    "alias_has_error_iff_head_needs_itself",
    cases,
    alias_has_error_iff_head_needs_itself,
  );
};

/* The entries whose projections are marked as depending on themselves. There is
   no other error. */
let marked_entries = (entries: Entries.t, m): list(int) => {
  /* A use can name the same label. Count only a dot defining a field,
     and count the field it defines, not the one it selects. */
  let field = (child, parent) => {
    open Util.OptUtil.Syntax;
    let* product = Statics.Map.lookup_typ(parent, m);
    switch (Typ.written_term(product.user_term)) {
    | Prod(fields) =>
      let* (name, _) =
        List.find_map(fields, ~f=entry =>
          Id.equal(Typ.rep_id(TupleEntry.value(entry)), child)
            ? Typ.match_tup_label(entry) : None
        );
      List.findi(entries.entries, ~f=(i, _) =>
        String.equal(Entries.label(i), name)
      )
      |> Option.map(~f=fst);
    /* Only fields of the product can be on a circle. */
    | _ => None
    };
  };
  let member = parent =>
    switch (Id.Map.find(m, parent)) {
    | Some(InfoMod({ user_term: { term: ModType(tp, _), _ }, _ })) =>
      Option.bind(TPat.head_name_of(tp), ~f=x =>
        List.findi(entries.entries, ~f=(i, _) =>
          String.equal(Entries.label(i), TyVar.written(x))
          || String.equal(Entries.bridge(i), TyVar.written(x))
        )
        |> Option.map(~f=fst)
      )
    /* Only a type item can supply a vertex of this generated module graph. */
    | _ => None
    };
  /* The dot can be under another binder or in an entry of its own. */
  let rec defining = (child, ancestors) =>
    switch (ancestors) {
    | [] => None
    | [parent, ...rest] =>
      switch (Option.first_some(field(child, parent), member(parent))) {
      | Some(_) as entry => entry
      | None => defining(parent, rest)
      }
    };
  let marked =
    List.filter_map(types_in(m), ~f=info =>
      switch (Typ.written_term(info.user_term), info.marks) {
      | (
          ProdProjection(_) | TypParamAp(_) | Var(_),
          [TypEntryDependsOnItself(_)],
        ) =>
        defining(Typ.rep_id(info.user_term), info.ancestors)
      /* Any other mark is counted below. */
      | _ => None
      }
    );
  if (List.length(errors(m)) != List.length(marked)) {
    QCheck.Test.fail_report("another error");
  };
  marked;
};

/* Following the head of an entry can come back to it. Each such
   circle has one mark, on a projection or type item on that circle. */
let one_mark_per_circle = (entries: Entries.t, m) => {
  let marked = marked_entries(entries, m);
  let circles = Entries.circles(entries);
  List.length(marked) == List.length(circles)
  && List.for_all(circles, ~f=circle =>
       List.exists(marked, ~f=List.mem(circle, ~equal=Int.equal))
     );
};

let entry_has_error_iff_head_needs_itself = ((entries, _) as sample) =>
  one_mark_per_circle(
    entries,
    statics(parse(Entries.circle_program(sample))),
  )
  && one_mark_per_circle(entries, statics(parse(Entries.members(entries))));

let circles =
  QuickAndSlow.law(
    ~quick=1,
    ~count=1000,
    "entry_has_error_iff_head_needs_itself",
    Entries.arb(~most=8),
    ~slow_cases=Entries.arb(~most=40),
    entry_has_error_iff_head_needs_itself,
  );

let qcheck_well_kinded =
  QuickAndSlow.law(
    ~quick=18,
    ~count=500,
    "A type made for a kind has it, and no kind error",
    ~slow_cases=arb_program(Gen.program(~wild=false)),
    arb_program(Gen.short_program(~wild=false)),
    items => {
      let m = statics(parse(items));
      List.iter(types_in(m), ~f=info =>
        if (has_kind_mark(info)) {
          says(info, "has a kind error");
        } else {
          /* A member's uses, including in later items, must know its kind. */
          switch (Typ.written_term(info.user_term), info.typ_kind) {
          | (Var(x), Unknown) when String.equal(TyVar.written(x), "Z") =>
            says(info, "lost the kind of the member")
          | _ => ()
          };
        }
      );
      let made =
        List.concat_map(items, ~f=item =>
          switch (item) {
          | Alias(d) => declared(d)
          | Module(_, ds) => List.concat_map(ds, ~f=declared)
          | Annotation(t)
          | Use(t) => member_kinds(t)
          }
        )
        |> show_kinds;
      let found = show_kinds(recorded(m));
      String.equal(made, found)
      || QCheck.Test.fail_reportf("made for %s, found %s", made, found);
    },
  );

let apply_nonfunction = t => Ap(t, [Some(Int)]);
let too_many = (fn, slots) => Ap(fn, slots @ [Some(Int)]);

/* [t] with one thing in it that breaks a kind, each way there is: an argument too
   many or too few, a type applied that is none, and a type function where a
   type is expected. */
let rec broken = (~is_proper, t: ty): list(ty) => {
  let here =
    switch (t) {
    | Ap(fn, slots) => [
        too_many(fn, slots),
        ...List.length(slots) > 1
             ? [Ap(fn, List.drop_last_exn(slots))] : [],
      ]
    /* No other form takes a number of types. */
    | _ => []
    };
  let of_proper = is_proper ? [apply_nonfunction(t), Abs(["z"], t)] : [];
  of_proper
  @ here
  @ List.concat_map(parts(t), ~f=((is_proper, t, put)) =>
      List.map(broken(~is_proper, t), ~f=put)
    );
};
let broken_item = (item: item): list(item) => {
  let decl = d =>
    List.map(broken(~is_proper=false, d.def), ~f=def =>
      {
        ...d,
        def,
      }
    );
  switch (item) {
  | Alias(d) => List.map(decl(d), ~f=d => Alias(d))
  | Module(m, ds) =>
    List.concat_mapi(ds, ~f=(i, d) =>
      List.map(decl(d), ~f=d' =>
        Module(m, List.mapi(ds, ~f=(j, d) => Int.equal(i, j) ? d' : d))
      )
    )
  | Annotation(t) =>
    List.map(broken(~is_proper=true, t), ~f=t => Annotation(t))
  | Use(_) => []
  };
};
let broken_program = (items: list(item)): list(list(item)) =>
  List.concat_mapi(items, ~f=(i, item) =>
    List.map(broken_item(item), ~f=item' =>
      List.mapi(items, ~f=(j, item) => Int.equal(i, j) ? item' : item)
    )
  );

/* What is annotated is used at the type once more, as it was before that was
   broken, so a broken type that did not become `?` would not fit. The number
   says which of the ways to break the program is taken. */
let qcheck_one_mark = {
  let with_uses =
    List.concat_map(~f=item =>
      switch (item) {
      | Annotation(t) => [item, Use(t)]
      | Alias(_)
      | Module(_)
      | Use(_) => [item]
      }
    );
  let break_ = ((items, n)) => {
    let items = with_uses(items);
    let ways = broken_program(items);
    (items, List.nth(ways, n % max(1, List.length(ways))));
  };
  let kind_marks = [
    "TypKindMismatch",
    "TypParamApplyArityMismatch",
    "TypParamApplyNonArrowKind",
  ];
  let cases = gen =>
    QCheck.make(
      QCheck.Gen.(pair(gen, int_bound(10_000))),
      ~print=
        case => {
          let (items, broken) = break_(case);
          Print.program(Option.value(broken, ~default=items));
        },
      ~shrink=QCheck.Shrink.(pair(Shrink.program, int)),
    );
  QuickAndSlow.law(
    ~quick=10,
    ~count=500,
    "One kind error gives one mark, and leaves the others as they are",
    ~slow_cases=cases(Gen.program(~wild=false)),
    cases(Gen.short_program(~wild=false)),
    case => {
      let (items, broken) = break_(case);
      QCheck.assume(Option.is_some(broken));
      /* A type in parentheses gives them its own marks, to show there too. */
      let errors = items =>
        List.filter(
          Test_Statics_AlphaRenaming.errors(parse(items)), ~f=error =>
          !String.is_prefix(error, ~prefix="Parenthesized type: ")
        );
      let (of_kinds, others) =
        List.partition_tf(errors(Option.value_exn(broken)), ~f=error =>
          List.exists(kind_marks, ~f=name =>
            String.is_suffix(error, ~suffix=": " ++ name)
          )
        );
      let before = errors(items);
      let show = String.concat(~sep="; ");
      if (List.length(of_kinds) != 1) {
        QCheck.Test.fail_reportf("kind errors: %s", show(of_kinds));
      };
      List.equal(String.equal, others, before)
      || QCheck.Test.fail_reportf(
           "other errors: %s, and before: %s",
           show(others),
           show(before),
         );
    },
  );
};

/* Whether there is a `?` in [ty]. None is generated, so what has one had an
   ill-kinded part. */
let has_hole =
  TypWalk.somewhere(ty =>
    switch (Typ.written_term(ty)) {
    | Unknown(Hole(EmptyHole | MultiHole(_))) => true
    /* No other form stands for an ill-kinded type. */
    | _ => false
    }
  );

/* Reusing the recorded kinds must give exactly the same recovery. */
let check_recorded = (m, info: Info.typ) => {
  /* The kind belongs to the closed type in the map. In particular,
     a definition that only returns to itself has become ? there. */
  let ty = info.ty;
  let own = Kinding.kind_of_typ(info.ctx, ty);
  if (!TypKind.equal(own, info.typ_kind)) {
    says(
      info,
      Printf.sprintf(
        "recorded as %s, and is %s",
        TypKind.to_string(info.typ_kind),
        TypKind.to_string(own),
      ),
    );
  };
  let any_kind = TypExpectation.equal(info.expects, AnyKindExpected);
  let erase = (~known=?, ()) =>
    Kinding.erase_kind_errors(~any_kind, ~known?, info.ctx, ty);
  let erased = erase();
  if (!Typ.fast_equal(erased, erase(~known=Statics.Map.kind_of(m), ()))) {
    says(info, "is erased otherwise by what is recorded");
  };
  erased;
};

let deferred_entry =
  Alcotest.test_case(
    "A deferred call of a type that is being defined takes what it leaves open",
    `Quick,
    () => {
      let check = (marks, src) => {
        let m =
          statics(Test_Statics_ParameterizedTypes.parse_menhir_exp(src));
        Alcotest.(check(list(string)))(
          src,
          marks,
          Test_Statics_AlphaRenaming.errors_in(m),
        );
        List.iter(types_in(m), ~f=info => ignore(check_recorded(m, info)));
      };
      /* What S takes is not known when its calls are read, but a call takes as
         many as it leaves open, and S as many as its last one does. */
      List.iter(
        [
          "module M1 = { type N2(a) = (rec S -> S(_, Int)(Int)(Int, Int, _)(_, _)); type N3(c, a) = c } in 0",
          "type A = rec S -> S(_)(_, _) in 0",
          "type A = A(_, _)(_) in 0",
          "let x : (rec S -> S(_, _)(Int, _)(Int, Int)) = ? in 0",
          "type A = rec S -> S(_, _)(Int, _)(Int)(_) in 0",
        ],
        ~f=check(["Type parameter application: TypParamApplyArityMismatch"]),
      );
      /* The first definition is bound while the errors are recorded. Its
         unbound u is not the binder of the same name further in. */
      let errors = binder =>
        Printf.sprintf(
          "type A = (x=u, y=A..x(Int), z=poly %s -> A..x..a) in 0",
          binder,
        )
        |> Test_Statics_ParameterizedTypes.parse_menhir_exp
        |> statics
        |> Test_Statics_AlphaRenaming.errors_in;
      Alcotest.(check(list(string)))(
        "an unbound name is not caught by a binder",
        errors("v"),
        errors("u"),
      );
      /* What is only itself is unknown, and so is a call of it. */
      List.iter(
        [
          "let x : (rec Self -> (x=(rec R2 -> R2)(_, _), y=Self..x))..y = ? in 0",
          "let x : (rec S -> (x=(rec R -> R)(_), y=S..x, z=S..y))..z = ? in 0",
        ],
        ~f=
          check([
            "Parenthesized type: TypOnlyItself",
            "Recursive type: TypOnlyItself",
          ]),
      );
      check(
        ["Recursive type: TypOnlyItself"],
        "type D = rec R -> R in let x : (rec S -> (y=[S..x], x=D(_)))..y = ? in 0",
      );
      List.iter(
        [
          "type A = (a=A..a) in type D = rec R -> A..a in let x : D(_) = 1 in 0",
          "type A = (a=A..a) in type D = rec R -> A..a in let x : (rec S -> (a=D(_), b=S..a))..b = 1 in 0",
          "type A = (a=A..a) in type D = rec R -> A..a in let x : (rec S -> (a=D(_, _), b=S..a, c=[S..b]))..c = [1] in 0",
          "type A(t) = (a=A(t)..b(_), b=A(t)..a) in 0",
        ],
        ~f=check(["Tuple projection: TypEntryDependsOnItself"]),
      );
    },
  );

let qcheck_recorded =
  QuickAndSlow.law(
    ~quick=26,
    ~count=500,
    "The recorded kind of a type is that it has in its scope, and what is marked is erased",
    ~slow_cases=arb_program(Gen.program(~wild=true)),
    arb_program(Gen.short_program(~wild=true)),
    items => {
      let m = statics(parse(items));
      let infos = types_in(m);
      let marked = List.filter(infos, ~f=has_kind_mark);
      /* An application of what has an unknown kind is never reduced, and keeps
         its arguments whatever kinds they have. */
      let must_go =
        List.filter(marked, ~f=info =>
          !
            List.exists(info.ancestors, ~f=id =>
              switch (Statics.Map.lookup_typ(id, m)) {
              | Some({ typ_kind: Unknown, _ }) => true
              | Some(_)
              | None => false
              }
            )
        );
      let show = Typ.pretty_print;
      List.iter(
        infos,
        ~f=info => {
          let erased = check_recorded(m, info);
          /* Check a signature and the type each member declares. */
          let whole =
            switch (info.ancestors) {
            | [parent, ..._] =>
              Option.value_map(
                Statics.Map.lookup_typ(parent, m), ~default=true, ~f=parent =>
                Typ.written_sig(parent.user_term)
              )
            | [] => true
            };
          let within = marked =>
            TypWalk.somewhere(
              part =>
                List.exists(marked, ~f=(info: Info.typ) =>
                  Id.equal(Typ.rep_id(part), Typ.rep_id(info.user_term))
                ),
              /* Closing a signature already erases ill-kinded parts.
                 Their original ids, and hence their marks, are on
                 the written type. */
              info.user_term,
            );
          if (whole && has_hole(erased) && !within(marked)) {
            says(info, "is erased to " ++ show(erased) ++ ", with no mark");
          };
          if (whole && !has_hole(erased) && within(must_go)) {
            says(info, "is marked, and stays " ++ show(erased));
          };
        },
      );
      true;
    },
  );

let repeated_fields =
  Alcotest.test_case(
    "a repeated field keeps its duplicate marks and drops its label",
    `Quick,
    () => {
      let check_field = (~extra_marks=[], defs, ty, rhs) => {
        let src = defs ++ "let v : " ++ ty ++ " = " ++ rhs ++ " in v.y";
        let exp = AtOnce.exp(src);
        let (m, _) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
        let sorted =
          List.sort(~compare=(a, b) =>
            String.compare(show_issue(a), show_issue(b))
          );
        Alcotest.(check(list(testable_issue)))(
          src,
          sorted([
            Marks([DuplicateLabel("y", FTemp.Typ.label("y"))]),
            Marks([DuplicateLabel("y", FTemp.Typ.label("y"))]),
            ...extra_marks,
          ]),
          sorted(List.map(errors(m), ~f=((_, ms)) => Marks(ms))),
        );
        Alcotest.(check(option(testable_typ)))(
          src,
          Some(
            List.is_empty(extra_marks)
              ? Typ.temp(Atom(Int)) : Typ.temp(Unknown(Internal)),
          ),
          synthesized_type(m, exp),
        );
      };
      let pair = "(y=Int, y=Bool)";
      let not_found = [Marks([LabelNotFound("y", [])])];
      check_field(~extra_marks=not_found, "", pair, "(1, true)");
      check_field(
        ~extra_marks=not_found,
        "",
        "(box=" ++ pair ++ ")..box",
        "(1, true)",
      );
      /* Extending `(y=Int)` with `(y=Int, y=Bool)` drops the repeated labels
         on the right, leaving `(y=Int, Int, Bool)`. */
      check_field("", "((y=Int) ... " ++ pair ++ ")", "(y=1, 2, true)");
      check_field(
        ~extra_marks=not_found,
        "type Id(a) = a in ",
        "Id(" ++ pair ++ ")",
        "(1, true)",
      );
      check_field(
        ~extra_marks=not_found,
        "type F(a,b) = (y=a, y=b) in ",
        "F(Int,Bool)",
        "(1, true)",
      );
    },
  );

/* Types that take something from a parameter `p`. Each way to write a type
   around another leaves it what it is, so `p` is a parameter still, and a `?` is
   one still. */
let taking_from_a_parameter = {
  let around = [
    ("", ""),
    ("(", ")"),
    ("(b=", ")..b"),
    ("(c=Int, b=", ")..b"),
    ("((b=", ") ... (c=Int))..b"),
    ("((c=Int) ... (b=", "))..b"),
    ("{ type Q = ", " }..Q"),
    ("Id(", ")"),
    ("First(", ", Int)"),
    ("At(", ")..b"),
  ];
  let takes = [
    ("", "..a"),
    ("(", " ... (a=Int))"),
    ("((a=Int) ... ", ")"),
  ];
  let programs = [
    ty => "type F(p) = " ++ ty ++ " in let x : F((a=Int)) = true in x",
    ty => "let x : poly p -> [" ++ ty ++ "] = ? in x",
    ty => "typfun p -> (? : " ++ ty ++ ")",
    ty =>
      "module D = { type F(p) = (b="
      ++ ty
      ++ ", c=Int) } in let x : D.F(Int) = ? in x",
    /* Unfolds for ever. */
    ty => "type F(p) = (b=" ++ ty ++ ", c=F([p])) in let x : F(Int) = ? in x",
  ];
  let wrap = (ty, (before, after)) => before ++ ty ++ after;
  let gen = depth =>
    QCheck.Gen.(
      let ways = list_size(int_range(0, depth), oneof_list(around));
      let* inside = ways;
      let* take = oneof_list(takes);
      let* outside = ways;
      /* What is taken is a `?`, and to take from that is no other error. */
      let* again = oneof_list([("", ""), ...takes]);
      let+ program = oneof_list(programs);
      let ty =
        List.fold(inside @ [take] @ outside @ [again], ~init="p", ~f=wrap);
      /* Only check the helper declarations this program uses. */
      let define = (name, definition) =>
        String.is_substring(ty, ~substring=name ++ "(")
          ? "type " ++ name ++ definition ++ " in " : "";
      define("Id", "(q) = q")
      ++ define("First", "(q, r) = q")
      ++ define("At", "(q) = (b=q)")
      ++ program(ty)
    );
  QuickAndSlow.law(
    ~quick=16,
    ~count=1000,
    "What is taken from a parameter is one error, however the parameter is written",
    ~slow_cases=QCheck.make(gen(3), ~print=Fn.id),
    QCheck.make(gen(1), ~print=Fn.id),
    program => {
      /* Parentheses show the marks of what is in them too. */
      let before = TypWalk.work^;
      let errors =
        List.filter(
          Test_Statics_AlphaRenaming.errors(
            Test_Statics_ParameterizedTypes.parse_menhir_exp(program),
          ),
          ~f=error =>
          !String.is_prefix(error, ~prefix="Parenthesized type: ")
        );
      let work = TypWalk.work^ - before;
      if (work > 20_000) {
        QCheck.Test.fail_reportf("takes %d steps", work);
      };
      switch (errors) {
      /* On the label if it names a member of a module. */
      | [error]
          when
            List.exists(
              [": TypWantProduct", ": ModuleTypeMemberNotFound"], ~f=suffix =>
              String.is_suffix(error, ~suffix)
            ) =>
        true
      | _ =>
        QCheck.Test.fail_reportf(
          "errors: %s",
          String.concat(~sep="; ", errors),
        )
      };
    },
  );
};

/* The parser of the law above leaves folds out. */
let through_a_fold =
  Alcotest.test_case(
    "What is taken from a parameter in a fold is an error", `Quick, () =>
    List.iter(
      [
        "type Fst(p) = (b=p)..b..a in let x : Fst((a=Int)) = true in x",
        "type Fst(p) = (b=^^fold(p))..b..a in let x : Fst((a=Int)) = true in x",
        "type Fst(p) = (^^fold((b=p))..b ... (a=Int))..a in let x : Fst((a=Int)) = true in x",
      ],
      ~f=program =>
      Alcotest.(check(list(string)))(
        program,
        ["Tuple projection: TypWantProduct"],
        Test_Statics_AlphaRenaming.errors(parse_exp(program)),
      )
    )
  );

/* It is unknown what it is, too, but it is no type that may have entries. */
let through_a_type_function =
  Alcotest.test_case(
    "What is taken from a type function that is not applied is an error",
    `Quick,
    () =>
    List.iter(
      [
        "type M(a) = { type T = a } in (1 : M..T)",
        "type P(a) = (b=a) in (1 : P..b)",
      ],
      ~f=program =>
      Alcotest.(check(list(string)))(
        program,
        ["Type variable: TypKindMismatch"],
        Test_Statics_AlphaRenaming.errors(parse_exp(program)),
      )
    )
  );

let check_type_errors = (~speed=`Quick, name, programs) =>
  Alcotest.test_case(name, speed, () =>
    List.iter(programs, ~f=((program, errors)) =>
      Alcotest.(check(list(string)))(
        program,
        errors,
        Test_Statics_AlphaRenaming.errors(parse_exp(program)),
      )
    )
  );

/* These types are unknown because of errors of their own. */
let from_an_unknown_type =
  check_type_errors(
    "Only a hole may have entries: what is unknown for an error has that error",
    [
      (
        "1 : Int(Int)..a",
        ["Type parameter application: TypParamApplyNonArrowKind"],
      ),
      (
        "type P(a) = (b=a) in type T = P(Int, Int) ... (c=Int) in 1",
        ["Type parameter application: TypParamApplyArityMismatch"],
      ),
      (
        "type F(p) = p(Int)..b in 1",
        ["Type parameter application: TypParamApplyNonArrowKind"],
      ),
      (
        "type Q = Int in let x : Q(Int)..b = 1 in x",
        ["Type parameter application: TypParamApplyNonArrowKind"],
      ),
      (
        "type P(a, b) = (x=a) in (1 : P(Int, _)..x)",
        ["Type parameter application: TypKindMismatch"],
      ),
      ("type A = A..b in 1", ["Type variable: TypWantProduct"]),
      (
        "type A(p) = A(Int)..b in 1",
        ["Type parameter application: TypWantProduct"],
      ),
      (
        "let a : (Int Bool)..x = 1 in a",
        [
          "Broken type: TypParseFailure",
          "Parenthesized type: TypParseFailure",
        ],
      ),
      (
        "theorem t = ((type y = ? in ?) : y.x) in ()",
        ["Module reference: TypFreeTypeVariable"],
      ),
      ("1 : Nope.b", ["Module reference: TypFreeTypeVariable"]),
      ("1 : (Nope ... (b=Int))..b", ["Type variable: TypFreeTypeVariable"]),
      ("1 : Nope(Int)..a", ["Type variable: TypFreeTypeVariable"]),
      /* A use has no error of its own. */
      (
        "type A = (A..b ... (c=Int)) in 1 : A..d",
        ["Type variable: TypWantProduct"],
      ),
      ("type T = (a=T)..c in 1 : T..d", ["Label: InvalidLabel"]),
      ("type T = (a=T) ... ? in 1 : T..a", []),
      ("type T = (a=T)..? in 1 : T..d", []),
      ("1 : ?..a", []),
      ("1 : ?(Int)..a", []),
    ],
  );

let recursive_entries =
  check_type_errors(
    "An alias may contain a recursive field but cannot depend on it for its shape",
    [
      /* Each rec and its parentheses report that t need not be a tuple. So
         Twice is `?`, and its use has no error of its own. */
      (
        "type Twice(t) = (rec R -> t) ... (rec S -> t) in type A = Twice(A) in 1",
        [
          "Parenthesized type: TypWantProduct",
          "Parenthesized type: TypWantProduct",
          "Recursive type: TypWantProduct",
          "Recursive type: TypWantProduct",
        ],
      ),
      ("type A = (a=A..b)..a in 1", ["Type variable: TypWantProduct"]),
      (
        "type A(t) = (a=A(t)..b)..a in 1",
        ["Type parameter application: TypWantProduct"],
      ),
      (
        "type A = ((a=Int) ... (a=A..b))..a in 1",
        ["Type variable: TypWantProduct"],
      ),
      ("type A = (a=A..b, c=?)..a in 1", ["Type variable: TypWantProduct"]),
      ("type A = (b=A)..b..a in 1", ["Type variable: TypWantProduct"]),
      (
        "type A = (a=(b=A))..a..b..c in 1",
        ["Type variable: TypWantProduct"],
      ),
      ("type A = (a=A)..a in 1", ["Type alias: TypOnlyItself"]),
      ("type A = (a=Int, b=[A]) in 1", []),
      ("type A = (a=(b=Int, c=A))..a..b in 1", []),
      ("type A = (a=A)..c..d in 1", ["Label: InvalidLabel"]),
      ("type A = (a=?, b=A)..a..c in 1", []),
      ("type A = ((a=A) ... ?)..a..b in 1", []),
    ],
  );

let recursive_applications =
  check_type_errors(
    "Only entries needed by the head of a type function or signature block it",
    [
      (
        "type Id(q) = q in type A = Id(A)..b in 1",
        ["Type variable: TypWantProduct"],
      ),
      (
        "type P(q) = (b=q) in type A = P(A..c)..b in 1",
        ["Type variable: TypWantProduct"],
      ),
      (
        "type A = (abs q -> (b=q))(A)..b..c in 1",
        ["Type variable: TypWantProduct"],
      ),
      /* The same type, with its parameter declared and written as `abs`. */
      (
        "type A(q) = A(q)..b in 1",
        ["Type parameter application: TypWantProduct"],
      ),
      (
        "type A = abs q -> A(q)..b in 1",
        ["Type parameter application: TypWantProduct"],
      ),
      (
        "type A(p) = abs q -> A(p)(q)..b in 1",
        ["Type parameter application: TypWantProduct"],
      ),
      ("type A = abs q -> (a=[A(q)]) in 1", []),
      /* A projection selects a type member. A value of the same name
         contributes nothing to its head, so the value's annotation
         cannot force a circular lookup. If there is only the value,
         it could be a module, and its annotation is asked. */
      (
        "type A = { type b = A..c }..b in 1",
        ["Type variable: TypWantProduct"],
      ),
      (
        "type A = { type B = Int; type a = A..b }..a in 1",
        ["Type variable: TypWantProduct"],
      ),
      (
        "type A = { let b : A..c }..b in 1",
        ["Type variable: TypWantProduct"],
      ),
      (
        "type A = { type B = Int; let a : A..b }..a in 1",
        ["Type variable: TypWantProduct"],
      ),
      ("type A = { type b = (c=Int); let b : A..c }..b in 1", []),
      (
        "type A = { type b = Int; let b : A..c }..b in 1",
        ["Type variable: TypWantProduct"],
      ),
      ("type A = A..b(Int) in 1", ["Type variable: TypWantProduct"]),
      (
        "type A = (a=A..b, a=Int)..a in 1",
        [
          "Label: DuplicateLabel",
          "Label: DuplicateLabel",
          "Label: InvalidLabel",
        ],
      ),
      ("type A = (a=A..b) in 1", ["Label: InvalidLabel"]),
      ("type Drop(q) = (b=Int) in type A = Drop(A..b) in 1", []),
    ],
  );

/* 3705/F19 */
let only_back_to_itself =
  check_type_errors(
    "A definition that only comes back to itself has an error and a head",
    [
      ("type x(?) = x in 1", ["Parameterized type alias: TypOnlyItself"]),
      (
        "type x(?) = x in 1 : x(Int)",
        ["Parameterized type alias: TypOnlyItself"],
      ),
      ("type x(?) = (x) in 1", ["Parameterized type alias: TypOnlyItself"]),
      /* The mark is on the head, with its parameters. */
      (
        "type x(?, a) = x in 1",
        [
          "Parameterized type alias: TypOnlyItself",
          "Parameterized type alias: TypOnlyItself",
        ],
      ),
      (
        "type x(?) = abs a -> x in 1",
        ["Parameterized type alias: TypOnlyItself"],
      ),
      (
        "type x(a) = abs ? -> x([a]) in 1",
        ["Parameterized type alias: TypOnlyItself"],
      ),
      (
        "type x(?) = rec y -> x in 1",
        ["Parameterized type alias: TypOnlyItself"],
      ),
      (
        "module M = { type x(?) = x; let a = 1 } in M.a",
        ["Parameterized type alias: TypOnlyItself"],
      ),
      ("1 : rec x -> abs ? -> x", ["Recursive type: TypOnlyItself"]),
      /* An application gives a type, whatever is known of the parameters. */
      ("type x(?) = x(Int) in 1", []),
      ("type x(?) = abs a -> + A(a) in 1", []),
      ("type T = T ... (a=Int) in 1 : T", ["Type variable: TypWantProduct"]),
      ("type T = (a=Int) ... T in 1 : T", ["Type variable: TypWantProduct"]),
      (
        "type T = T ... T in 1 : T",
        ["Type variable: TypWantProduct", "Type variable: TypWantProduct"],
      ),
      (
        "type T = T ... (a=Int) in type U = (T, Int) in (1, 2) : U",
        ["Type variable: TypWantProduct"],
      ),
      (
        "type T = (x=T ... (a=Int), y=Int)..x in 1 : T",
        ["Type variable: TypWantProduct"],
      ),
      (
        "type I(a) = a in type T = I(T ... (a=Int)) in 1 : T",
        ["Type variable: TypWantProduct"],
      ),
      (
        "type I(a) = a in type T = I(T) ... (a=Int) in 1 : T",
        ["Type variable: TypWantProduct"],
      ),
      /* A field can lead back to an extension even when it has no head. */
      (
        "type T = Int ... (a=T) in let x : T = ? in let y : T = x in 0",
        ["Base type: TypWantProduct"],
      ),
      (
        "type T = (?=Int) ... (a=T) in let x : T = ? in let y : T = x in 0",
        [],
      ),
      /* The extension has a tuple, whose entry comes back. */
      ("type P(a, b) = b in type T = P(Int, (x=T) ... (a=Int)) in ? : T", []),
    ],
  );

/* A definition whose head is only itself has one error and no other: that there is
   nothing else, or that it is no tuple where it is extended. */
let only_itself_is_one_error = ((extended, program)) =>
  List.equal(
    String.equal,
    Test_Statics_AlphaRenaming.errors(parse_exp(program))
    |> List.map(~f=error => List.last_exn(String.split(error, ~on=' ')))
    |> List.dedup_and_sort(~compare=String.compare),
    [extended ? "TypWantProduct" : "TypOnlyItself"],
  );

/* The way back goes through brackets, type functions that give their argument, and
   extensions, or through binders where the number of parameters is a hole. */
let only_itself = {
  let draw = {
    open QCheck.Gen;
    let+ with_hole = bool
    and+ ways = list_size(int_range(0, 4), int_range(0, 3))
    and+ is_used = bool;
    let around = (def, way) =>
      switch (with_hole, way) {
      | (_, 0) => "(" ++ def ++ ")"
      | (true, 1) => "(abs a -> " ++ def ++ ")"
      | (true, _) => "(abs ? -> " ++ def ++ ")"
      | (false, 1) => "Second(Int, " ++ def ++ ")"
      | (false, 2) => "(" ++ def ++ " ... (a=Int))"
      | (false, _) => "((b=Int) ... " ++ def ++ ")"
      };
    (
      !with_hole && List.exists(ways, ~f=way => way >= 2),
      "type Second(a, b) = b in type T"
      ++ (with_hole ? "(?)" : "")
      ++ " = "
      ++ List.fold(ways, ~init=with_hole ? "T" : "Second(Int, T)", ~f=around)
      ++ " in 1"
      ++ (is_used && !with_hole ? " : T" : ""),
    );
  };
  QuickAndSlow.law(
    ~quick=20,
    ~count=200,
    "only_itself_is_one_error",
    QCheck.make(draw, ~print=snd),
    only_itself_is_one_error,
  );
};

let extension_is_explained =
  Alcotest.test_case(
    "What keeps an extension from being determined is said under a projection too",
    `Quick,
    () =>
    Alcotest.(check(int))(
      "(? ... (b=Int))..b",
      1,
      Id.Map.data(
        Test_Statics_Prelude.statics(parse_exp("1 : (? ... (b=Int))..b")),
      )
      |> List.filter_map(~f=(info: Info.t) =>
           switch (info) {
           | InfoTyp({
               user_term: ty,
               message:
                 Some(
                   TypOk(
                     TypeUnderdetermined(ProdExtensionUnderdetermined([_])),
                   ),
                 ),
               _,
             }) =>
             switch (Typ.written_term(ty)) {
             | ProdExtension(_) => Some(Typ.rep_id(ty))
             | _ => None
             }
           /* Only the extension is sought. */
           | _ => None
           }
         )
      |> List.dedup_and_sort(~compare=Id.compare)
      |> List.length,
    )
  );

let tests = (
  "Statics.Kinds",
  entries
  @ alias_needs_itself
  @ only_itself
  @ circles
  @ qcheck_well_kinded
  @ qcheck_recorded
  @ qcheck_one_mark
  @ taking_from_a_parameter
  @ [
    only_back_to_itself,
    {
      /* Each level uses its own binder. Closing the next signature twice
         per binder makes even these short definitions impractical. */
      let rec chain = (~project, ~explicit, i) => {
        let r = "R" ++ Int.to_string(i);
        let next =
          i == 0
            ? ""
            : (
                explicit
                  ? "; let rest : "
                  : "; type R" ++ Int.to_string(i - 1) ++ " = "
              )
              ++ chain(~project, ~explicit, i - 1);
        let body = "{ let r : " ++ r ++ next ++ " }";
        (explicit ? "rec " ++ r ++ " -> " : "")
        ++ (project ? "{ type P = " ++ body ++ " }..P" : body);
      };
      let nested = (~explicit=false, ~project=false, n) =>
        "type R"
        ++ Int.to_string(n)
        ++ " = "
        ++ chain(~explicit, ~project, n)
        ++ " in 1";
      check_type_errors(
        ~speed=`Slow,
        "Nested signatures keep each self reference at the kind of its own binder",
        [
          (nested(17), []),
          (nested(~explicit=true, 17), []),
          (nested(~project=true, 12), []),
        ],
      );
    },
    check_type_errors(
      "Recursive projections check both the result and the kind of the binder",
      [
        (
          "type R = { type U(a) = {let n:a; let m:R(a)} }..U in fun (m:R(Int)) -> (m.n:Bool)",
          ["Module projection: ExpectationMismatch"],
        ),
        (
          "type R = rec R -> {type U(a) = {let n:a; let m:R}}..U in 1",
          ["Type variable: TypKindMismatch"],
        ),
      ],
    ),
    check_type_errors(
      "A signature sees its enclosing binder at its kind and keeps recursive entries",
      [
        (
          "let m : (rec R -> { type T = Int; let x : R..T }) = { type T = Int; let x = \"oops\" } in m",
          ["String literal: ExpectationMismatch"],
        ),
        (
          "type R = { type T = Int; let self : () -> R; let x : R..T } in let m : R = { type T = Int; let self = fun () -> ?; let x = \"oops\" } in m",
          ["String literal: ExpectationMismatch"],
        ),
        (
          "let f : poly a -> { let x : a(Int) } = typfun a -> { let x = 1 } in f@<Int>.x",
          ["Type parameter application: TypParamApplyNonArrowKind"],
        ),
        (
          "type F(a) = { let x : F } in let m : F(Int) = { let x = 1 } in m",
          ["Type variable: TypKindMismatch"],
        ),
        (
          "type U = (abs a -> { let x : a(Int) })(Int) in let m : U = { let x = 1 } in m",
          ["Type parameter application: TypParamApplyNonArrowKind"],
        ),
        (
          "let x : (rec A -> { type T = Int; type U = A..T; let x : U }) = {type T = Int; type U = Int; let x = true} in x",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "let m : (rec R -> { type T = Int; let x : R..T }) = { type T = Int; let x = 3 } in m",
          [],
        ),
        (
          "type R = { type T = Int; let self : () -> R; let x : R..T } in let m : R = { type T = Int; let self = fun () -> ?; let x = 3 } in m",
          [],
        ),
      ],
    ),
    check_type_errors(
      "Recursive module paths report one mark per cycle and keep guarded entries",
      [
        (
          "type R = { module Self : R; type T = Self.T; let x : T } in 1",
          ["Module projection: TypEntryDependsOnItself"],
        ),
        (
          "type R = { module Self : R; type A = Self.B; type B = Self.A; let x : A } in 1",
          ["Module projection: TypEntryDependsOnItself"],
        ),
        (
          "type R = { module Self : R; type T = Self.Self.T; let x : T } in 1",
          ["Module projection: TypEntryDependsOnItself"],
        ),
        (
          "type R = { module A : { module B : R }; type T = A.B.T; let x : T } in 1",
          ["Module projection: TypEntryDependsOnItself"],
        ),
        (
          "type R = { type T = R..T; let x : T } in 1",
          ["Module projection: TypEntryDependsOnItself"],
        ),
        (
          "type R = { module Self : R; type T = Int; let x : Self.T } in fun (r : R) -> r.x + 1",
          [],
        ),
        (
          "type R = { module Self : R; type T = + Z + S(Self.T); let x : T } in 1",
          [],
        ),
        (
          "type R = { module Self : R; type T = (x = Self.T); let x : T } in 1",
          [],
        ),
        (
          "type R = { module Self : R; type T = Int; let x : Self.Self.T } in fun (r : R) -> (r.x : Bool)",
          ["Module projection: ExpectationMismatch"],
        ),
      ],
    ),
    check_type_errors(
      "A recursive signature exposes submodules in the middle of a path",
      [
        (
          "type R = { module M : {type T = Int}; let r : R } in let y : R..M..T = true in y",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "type R = { module M : {type T = Int}; type M = {type T = Bool}; let r : R } in let y : R..M..T = true in y",
          [],
        ),
        (
          "type R(a) = { module M : {type T = a}; let r : R(a) } in let y : R(Int)..M..T = true in y",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "type R(a) = { module M : {type T = a}; let r : R(a) } in fun (x : R(Int)) -> (true : x.M.T)",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "type R = { module Self : R; type T = Int; type Self = Bool } in let y : R..Self..T = true in y",
          ["Module projection: TypWantProduct"],
        ),
        (
          "type R = { module M : {type T = Int}; type M = Bool; let r : R } in let y : R..M = true in y",
          [],
        ),
        (
          "type R(a) = { module Self : R(a); type T = Self.T; let x : T } in 1",
          ["Module projection: TypEntryDependsOnItself"],
        ),
      ],
    ),
    check_type_errors(
      "A recursive definition with entries roots its own paths beside a module of its name",
      [
        (
          "type R = { module Self : R; type Self = Bool; type T = Int; let x : Self.Self.T } in fun (r : R) -> (r.x : Bool)",
          ["Module projection: ExpectationMismatch"],
        ),
        (
          "module T = {} in type T = (a = Int) ... (b = T..a) in (true : T..b)",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "module T = { type a = Bool } in type T = (a=Int, b=T..a) in (true : T..b)",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "module T = { type a = Bool } in type T = (a=Int, b=T..a) in (1 : T..b)",
          [],
        ),
        (
          "module T = { type a = Bool } in (true : (rec T -> (a=Int, b=T..a))..b)",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "module T = {} in type T = (a = + X + Y(T..b), b = + Z(T..a)) in 0",
          [],
        ),
        (
          "module T = { type a = Bool } in module N = { type T = (a=Int, b=T..a) } in (true : N.T..b)",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "module M = {type T=Int} in type M = M.T in (true : M)",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "module T = { type a = Bool } in type S = { type T = (a=Int, b=T..a) } in (true : S..T..b)",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "module T = { type a = Bool } in type S = { type T = (a=Int, b=T..a) } in (1 : S..T..b)",
          [],
        ),
        (
          "module M = {type T = Bool} in type M = {type T = Int; let x : M..T} in fun (m:M) -> (m.x : Bool)",
          ["Module projection: ExpectationMismatch"],
        ),
      ],
    ),
    check_type_errors(
      "Only a value whose type reduces to a signature starts a path before an older type",
      [
        ("type p = (t=Bool) in let p : p..t = true in (p : p..t)", []),
        (
          "type p = (t=Bool) in let p : Option(Int) = None in (true : p..t)",
          [],
        ),
        (
          "module M = { type T = Bool } in type M = Option(Int) in (true : M.T)",
          [],
        ),
        (
          "module M = {type T = Int} in type M = (x=Bool)..x in let x : M.T = 1 in x",
          [],
        ),
        (
          "module M = {type T = Int} in type M = (abs a -> a)(Bool) in let x : M.T = 1 in x",
          [],
        ),
        (
          "type Id(a) = a in type p = { type T = Int } in let p : Id(Bool) = true in (1 : p..T)",
          [],
        ),
        (
          "type p = (t=Bool) in let p : (x=Bool) = (x=true) in (true : p..t)",
          [],
        ),
        (
          "type t = (x = Int) in let t : (q = Bool)..q = true in (true : t..x)",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "type t = (x = Int) in let t : (q = Bool) ... (p = Int) = (q=true, p=1) in (true : t..x)",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "module M = { type T = Bool } in type M = (k = (T=Int))..k in (true : M..T)",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "type t = (x = Int) in let t : (k = { type x = Bool })..k = {type x = Bool} in (true : t.x)",
          [],
        ),
        (
          "module M = { type T = Bool } in type S = { type M = Option(Int); let y : M.T } in fun (s:S) -> (s.y : Int)",
          ["Module projection: ExpectationMismatch"],
        ),
        (
          "type p = (t=Bool) in type S = {let p:Option(Int); let y:p..t} in fun (s:S) -> (s.y:Int)",
          ["Module projection: ExpectationMismatch"],
        ),
        (
          "module M = {type T=Int} in type S = {type Id(a)=a; type M = Id(Bool); let y:M.T} in fun (s:S) -> (s.y:Bool)",
          ["Module projection: ExpectationMismatch"],
        ),
        (
          "module M = {type T=Int} in type S = {type P = (t=Bool); type M = P..t; let y:M.T} in fun (s:S) -> (s.y:Bool)",
          ["Module projection: ExpectationMismatch"],
        ),
      ],
    ),
    check_type_errors(
      "A cycle within a submodule goes through the same entry as a path from outside",
      [
        (
          "type R = { module N : { type T = R..N..T } } in (1 : R..N..T)",
          ["Module projection: TypEntryDependsOnItself"],
        ),
        (
          "type R = { module N : { type T = R..N..T; let x : T } } in 1",
          ["Module projection: TypEntryDependsOnItself"],
        ),
        (
          "type R = { type N = { type T = R..N..T }; let x : N..T } in 1",
          ["Module projection: TypEntryDependsOnItself"],
        ),
        (
          "type P = (m = { type T = P..m..T }) in (1 : P..m..T)",
          ["Module projection: TypEntryDependsOnItself"],
        ),
        (
          "type P = (m = { type T = P..m..T; let x : T }) in 1",
          ["Module projection: TypEntryDependsOnItself"],
        ),
        (
          "type S = {module P : {type T=S..P..T}} in 1",
          ["Module projection: TypEntryDependsOnItself"],
        ),
        (
          "type S = {module P : {type T=S..P..U; type U=S..P..T}} in 1",
          ["Module projection: TypEntryDependsOnItself"],
        ),
        (
          "type S = {module P : {type T=S..P..U; type U=Int}} in let y : S..P..T = true in y",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "type S = {type A = {module P : {module Q : {type T=S..A..P..Q..U; type U=Int}}}} in let y : S..A..P..Q..T = true in y",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "type R = { module N : { type T = [R..N..T]; let x : T } } in 1",
          [],
        ),
        (
          "type S = {module P : { module Q : {type T=S..P..Q..T}}} in 1",
          ["Module projection: TypEntryDependsOnItself"],
        ),
        (
          "type R = { module P : { module Self : R }; type T = R..P..Self..T } in 1",
          ["Module projection: TypEntryDependsOnItself"],
        ),
        (
          "type R = { module P : { module Self : R }; type T = Int; let y : R..P..Self..T } in fun (r:R) -> (true:r.P.Self.T)",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "type R = { module P : { type X = (a=Int); type T=R..P..X..a } } in (true:R..P..T)",
          ["Boolean literal: ExpectationMismatch"],
        ),
      ],
    ),
    check_type_errors(
      "A recursive type can expose its entries through a binder, application or projection",
      [
        (
          "module T={type a=Bool} in type T=(abs a -> a)((a=Int,b=T..a)) in (true:T..b)",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "module T={type a=Bool} in type I(a)=a in type T=I((a=Int,b=T..a)) in (true:T..b)",
          ["Boolean literal: ExpectationMismatch"],
        ),
        ("module T={} in type T=rec X -> (a=Int,b=T..a) in 0", []),
        (
          "module T={type a=Bool} in type T=rec X -> (a=Int,b=T..a,r=[X]) in (true:T..b)",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "module T={type a=Bool} in type T=(v=(a=Int,b=T..a))..v in (true:T..b)",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "module T={type a=Bool} in type F(q)=(a=Int,b=q) in type T=F(T..a) in (true:T..b)",
          ["Boolean literal: ExpectationMismatch"],
        ),
        ("module T={type a=Bool} in type T=T.a in (true:T)", []),
        (
          "module T={type a=Bool} in type T=rec X -> [T.a] in ([1]:T)",
          ["Number literal: ExpectationMismatch"],
        ),
        (
          "module T={type a=Bool} in type T=(abs u-> [u])(T.a) in ([1]:T)",
          ["Number literal: ExpectationMismatch"],
        ),
        (
          "module T={type a=Bool} in type I(a)=a in type T=I((a=Int,b=T..a)) in (1:T..b)",
          [],
        ),
      ],
    ),
    check_type_errors(
      "Only a module value can take the place of an older type after reduction",
      [
        (
          "type p=(t=Bool) in type S={let p:(abs a -> Int)({});let y:p..t} in 0",
          [],
        ),
        (
          "type p=(t=Bool) in type I(a)=Int in type S={let p:I({});let y:p..t} in 0",
          [],
        ),
        (
          "type p=(t=Bool) in type S={module X:{type A=Int};let p:X.A;let y:p..t} in 0",
          [],
        ),
        (
          "typfun a -> type m = (t = + A + B) in fun (m : (x=a)..x) -> case (A : m..t) | A => 1 end",
          [
            "Case expression: InexhaustiveMatch",
            "Case expression: InexhaustiveMatch",
          ],
        ),
        (
          "typfun a -> type m = (t = + A + B) in type I(b)=b in fun (m : I(a)) -> case (A : m..t) | A => 1 end",
          [
            "Case expression: InexhaustiveMatch",
            "Case expression: InexhaustiveMatch",
          ],
        ),
        (
          "typfun a -> module M = { type T = + A + B } in type M = (x=a)..x in case (A : M.T) | A => 1 end",
          [
            "Case expression: InexhaustiveMatch",
            "Case expression: InexhaustiveMatch",
          ],
        ),
        (
          "type p=(t=Bool) in type S={module X:{type B=Int;type A=B};let p:X.A;let y:p..t} in fun(s:S) -> (s.y:Int)",
          ["Module projection: ExpectationMismatch"],
        ),
        (
          "type p=(t=Bool) in type S={module X:{type A={type t=Int}};let p:X.A;let y:p.t} in fun(s:S) -> (s.y:Bool)",
          ["Module projection: ExpectationMismatch"],
        ),
        (
          "module T={type a=Bool} in type T=(abs a -> a)((a=Int,b=T..a,c={})) in (true:T..b)",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "module T={type a=Bool} in type I(a)=a in type T=I({type a=Int;type b=T..a}) in (true:T..b)",
          ["Boolean literal: ExpectationMismatch"],
        ),
      ],
    ),
    check_type_errors(
      "A type member without entries exists even when completion omits it",
      [
        (
          "type F(p)={type Q=p}..Q..a in 1",
          ["Module projection: TypWantProduct"],
        ),
        (
          "module A={type T(a)=a} in (1:A.T..a)",
          ["Module projection: TypKindMismatch"],
        ),
        (
          "module A={type T=Int} in (1:A.T..a)",
          ["Module projection: TypWantProduct"],
        ),
        (
          "module A={type T=Int} in (1:A.Z.a)",
          ["Module reference: ModuleTypeMemberNotFound"],
        ),
        (
          "type F(p) = {type Q=p}..Q..a in let x : F((a=Int)) = true in x",
          ["Module projection: TypWantProduct"],
        ),
        (
          "type Id(q) = q in let x : poly p -> [((a=Int) ... Id({ type Q = (c=Int, b=p)..b }..Q..a))] = ? in x",
          ["Module projection: TypWantProduct"],
        ),
      ],
    ),
    check_type_errors(
      "A recursive member keeps its own parameters when selected or unfolded",
      [
        ("type R = {type F(a) = [R..F(a)]} in ([] : R..F(Int))", []),
        (
          "type R = {type F(a) = [R..F(a)]} in (true : R..F(Int))",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "type R = { type F(a) = (a, Option(R..F(a))) } in let y : R..F(Int) = (1, None) in y",
          [],
        ),
        (
          "type R = { type F(a) = (a, Option(R..G(a))); type G(a) = (a, Option(R..F(a))) } in let y : R..F(Int) = (1, None) in y",
          [],
        ),
        (
          "type R = { module Self : R; type F(a) = (a, Option(Self.F(a))) } in let y : R..F(Int) = (1, None) in y",
          [],
        ),
        (
          "type R = {type F(a) = [R..F(a)]} in ([] : R..F(Int, Bool))",
          ["Type parameter application: TypParamApplyArityMismatch"],
        ),
        (
          "type R = {type F(a) = [R..F(a)]} in ([] : R..F)",
          ["Module projection: TypKindMismatch"],
        ),
        (
          "type R = {type F(a,b) = [R..F(b,a)]} in ([] : R..F(Int, Bool))",
          [],
        ),
        ("type R(t)={type F(a)=[R(t)..F(a)]} in ([] : R(Int)..F(Bool))", []),
        (
          "type R={type F(a)=abs b -> [R..F(a)(b)]} in ([] : R..F(Int)(Bool))",
          [],
        ),
        ("type R = {type F(a) = [R..F([a])]} in ([] : R..F(Int))", []),
        /* At growing arguments the owner is a family, but the folded
           entries themselves are proper types. */
        (
          "type R(a) = (x=[R([a])..y], y=[R([a])..x], v=a) in ([] : R(Int)..x)",
          [],
        ),
        (
          "type R = (x=[(rec U -> (data=R..y, tail=[U]))..data], y=[R..x]) in ([] : R..x)",
          [],
        ),
        (
          "type R(a) = {type F = [R([a])..F]; type G(b) = [R([a])..G(b)]} in (([] : R(Int)..F), ([] : R(Int)..G(Bool)))",
          [],
        ),
      ],
    ),
    check_type_errors(
      "A recursive member agrees only through its constructors",
      [
        (
          "type R={type F(a)=(a,Option(R..F(a)))} in let y:R..F(Int)=(true, None) in y",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "type R={type F(a)=(a,Option(R..F(a)))} in let y:R..F(Int)=(1, None) in (y:R..F(Bool))",
          ["Variable reference: ExpectationMismatch"],
        ),
        /* F is only itself and reads `?`, which is an error at F. */
        (
          "type R={type F(a)=R..F(a)} in 1",
          ["Module projection: TypEntryDependsOnItself"],
        ),
        (
          "type R={type F(a)=R..F(a)} in (true:R..F(Int))",
          ["Module projection: TypEntryDependsOnItself"],
        ),
        (
          "type R={type F(a)=R..G(a);type G(a)=R..F(a)} in (1 : R..F(Bool))",
          ["Module projection: TypEntryDependsOnItself"],
        ),
      ],
    ),
    check_type_errors(
      "Read a signature member after the signatures on which its type depends",
      [
        (
          "fun (m : { module P : { type A = Int }; module Q : { type T = P.A }; type U = Q.T }) -> 1",
          [],
        ),
        (
          "type S = { module P : { type A = Int }; module Q : { type T = P.A }; type U = Q.T } in 1",
          [],
        ),
        (
          "type S = { let p : { type A = Int }; let q : { type T = p.A }; type U = q.T } in 1",
          [],
        ),
        (
          "type S = { module P : { type A = Int }; module Q : { type T = P.A }; module R : {type U=Q.T} } in 1",
          [],
        ),
        (
          "type S = { module P : { type A(a) = a }; module Q : { type T = P.A(Int) }; type U = Q.T } in 1",
          [],
        ),
        (
          "module M : { module P : { type A = Int }; module Q : { type T = P.A }; type U = Q.T } = {module P={type A=Int};module Q={type T=Int};type U=Int} in (1:M.U)",
          [],
        ),
        (
          "type S={module P:{type A={type T=Int}}; module Q:P.A; type U=Q.T} in 1",
          [],
        ),
        (
          "type S={module P:{type A=Int}; module Q:{type B=P.A};module R:{type C=Q.B};type T=R.C} in (true:S..T)",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "type S={module P:{type A=Bool}; module Q:{type T=P.A};type U=Q.T} in (true:S..U)",
          [],
        ),
        (
          "type S={module P:{type A=Bool}; module Q:{type T=P.A};type U=Q.T} in (1:S..U)",
          ["Number literal: ExpectationMismatch"],
        ),
        (
          "type S={module P:{type A=Bool}; module Q:{type T=P.W};type U=Q.T} in 1",
          ["Module member: ModuleTypeMemberNotFound"],
        ),
        (
          "type S={module P:{type A=Int}; module Q:{type T=P.A}; type P=Bool;type U=Q.T} in (1:S..U)",
          [],
        ),
      ],
    ),
    check_type_errors(
      "A deferred slot in a recursive member survives until its owner is known",
      [
        (
          "type R={type F(a,b)=[R..F(_,b)(a)]} in let x:R..F(Int,Bool)=[] in (x:[R..F(Int,Bool)])",
          [],
        ),
        (
          "type R={type F(a,b)=[R..F(_,_)(_,b)(a)]} in let x:R..F(Int,Bool)=[] in (x:[R..F(Int,Bool)])",
          [],
        ),
        (
          "type R={type F(a,b)=[(a,b,R..F(_,a)(b))]} in let x:R..F(Int,Bool)=[] in (x:[(Int,Bool,R..F(Bool,Int))])",
          [],
        ),
        (
          "type R={type F(a,b)=[(a,b,R..F(_,a)(b))]} in let x:R..F(Int,Bool)=[] in (x:[(Int,Bool,R..F(Int,Bool))])",
          ["Variable reference: ExpectationMismatch"],
        ),
        (
          "type R={module Self:R;type F(a,b)=[Self.F(_,b)(a)]} in let x:R..F(Int,Bool)=[] in (x:[R..F(Int,Bool)])",
          [],
        ),
        (
          "type R={type Self=R;type F(a,b)=[Self..F(_,b)(a)]} in let x:R..F(Int,Bool)=[] in (x:[R..F(Int,Bool)])",
          [],
        ),
        (
          "type R(t)={type F(a,b)=[R(t)..F(_,b)(a)]} in let x:R(Int)..F(Int,Bool)=[] in (x:[R(Int)..F(Int,Bool)])",
          [],
        ),
        (
          "type R={type F(a,b)=[R..F(_,b)(a,b)]} in 1",
          ["Type parameter application: TypParamApplyArityMismatch"],
        ),
        (
          "type R={type F(a,b)=[R..F(_,b)]} in 1",
          ["Type parameter application: TypKindMismatch"],
        ),
        (
          /* As above, F is only itself. */
          "type R={type F(a,b)=R..F(_,b)(a)} in let x:R..F(Int,Bool)=1 in x",
          ["Module projection: TypEntryDependsOnItself"],
        ),
      ],
    ),
    check_type_errors(
      "A path sees a signature through every recursive binder",
      [
        (
          "(true : {module P : rec X -> rec Y -> {type T=Int}}..P..T)",
          ["Boolean literal: ExpectationMismatch"],
        ),
        ("fun (m:rec X -> rec Y -> {type T=Int}) -> (1:m.T)", []),
        (
          "type R={module P : rec X -> rec Y -> {type T=Int}} in fun (m:R) -> (true:m.P.T)",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "fun (m:rec X -> rec Y -> X) -> (1:m.T)",
          ["Recursive type: TypOnlyItself"],
        ),
        (
          "fun (m:rec X -> rec Y -> (T=Int)) -> (1:m.T)",
          ["Module reference: TypWantModule"],
        ),
        (
          "type R = rec X -> rec Y -> {module N:R;type U=Int} in fun (m:R) -> (true:m.N.N.U)",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "type I = rec X -> abs a -> rec Y -> a in fun (m:I({type T=Int})) -> (true:m.T)",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "type R = rec X -> rec Y -> {type T=X..T} in fun (m:R) -> (true:m.T)",
          ["Module projection: TypEntryDependsOnItself"],
        ),
        (
          "type R = rec X -> rec Y -> { type T=Int;let x:T } in let m:R={type T=Int; let x=1} in let y:m.T=m.x in y+1",
          [],
        ),
      ],
    ),
    through_a_fold,
    through_a_type_function,
    from_an_unknown_type,
    recursive_entries,
    check_type_errors(
      "An alias leaving scope is substituted even at a recursive entry",
      [
        ("type A = (x=[A..x]) in fun (z : A..x) -> z", []),
        ("type A = (x=[A..x]) in { let f = fun (z : A..x) -> z }", []),
        (
          "let f = (type A = (x=[A..x]) in fun (z : A..x) -> z) in f(1)",
          ["Number literal: ExpectationMismatch"],
        ),
      ],
    ),
    recursive_applications,
    recursive_arguments,
    deferred_entry,
    check_type_errors(
      "Deferring a slot on a hole is gradual through an unrolling too",
      [
        ("let x : (rec R -> ?)(_) = 1 in 0", []),
        (
          "type D = rec R -> ? in let x : (rec S -> (a=D(_), b=S..a))..b = 1 in 0",
          [],
        ),
        (
          "type V = (rec R -> R)(_, Option) in 0",
          [
            "Parenthesized type: TypOnlyItself",
            "Recursive type: TypOnlyItself",
            "Type variable: TypKindMismatch",
          ],
        ),
      ],
    ),
    check_type_errors(
      "A type application demands its callee, even inside a recursive field",
      [
        (
          "type A = (x=A..x(Int)) in 1",
          ["Tuple projection: TypEntryDependsOnItself"],
        ),
        (
          "type A(t) = (x=A([t])..y(_)(t),y=A(t)..x) in 1",
          ["Tuple projection: TypEntryDependsOnItself"],
        ),
        (
          "type A = (x=[A..x(Int)..y]) in 1",
          ["Type parameter application: TypParamApplyNonArrowKind"],
        ),
      ],
    ),
    check_type_errors(
      "A type that is only itself at more or fewer arguments is one error",
      [
        (
          "type X = X(Int) in let x : X ... (a=Int) = ? in x",
          ["Type alias: TypOnlyItself"],
        ),
        (
          "type X(t) = X(t)(Int) in let x : X(Int)..a = ? in x",
          ["Parameterized type alias: TypOnlyItself"],
        ),
        (
          "type X = abs a -> X in let x : X(Int)..a = ? in x",
          ["Type alias: TypOnlyItself"],
        ),
      ],
    ),
    check_type_errors(
      "Finding the result kind does not demand a supplied argument",
      [
        (
          "type First(a,b) = a in type A = (x=rec S -> First(S,A..x), y=A..x) in 1 : A..y",
          ["Recursive type: TypOnlyItself"],
        ),
        (
          "type First(a,b) = a in type A = (x=rec S -> First(A..x,S)) in 1",
          ["Tuple projection: TypEntryDependsOnItself"],
        ),
        (
          "type First(a,b) = a in type A = (x=rec S -> First(S,Option)) in 1",
          ["Type variable: TypKindMismatch"],
        ),
      ],
    ),
    check_type_errors(
      "Finding the entries of a loop through nested binders terminates",
      [
        (
          "type A = rec B -> A in let x : A ... (z=Int) = ? in x",
          ["Type alias: TypOnlyItself"],
        ),
        (
          "type A(t) = rec B -> A([t]) in let x : A(Int)..z = ? in x",
          ["Parameterized type alias: TypOnlyItself"],
        ),
        (
          "type A = (x=rec S -> A..x) in let x : A..x ... (z=Int) = ? in x",
          ["Tuple projection: TypEntryDependsOnItself"],
        ),
        (
          "type A = (x=rec S -> rec U -> S, y=A..x) in 1 : A..y",
          ["Recursive type: TypOnlyItself"],
        ),
        (
          "type A = rec S -> (x=Int, y=A..x, z=[S]) in true : (A ... (w=Int))..y",
          ["Boolean literal: ExpectationMismatch"],
        ),
      ],
    ),
    check_type_errors(
      "An entry needs its operand even through deferral, a missing label or a recursive binder",
      [
        (
          "type A(s,t) = A(s,_)(t)..b in 1",
          ["Type parameter application: TypWantProduct"],
        ),
        ("type A = (rec b -> A)..? in 1", ["Type variable: TypWantProduct"]),
        (
          "type G(q) = rec b -> q in type A = G(A)..? in 1",
          ["Type variable: TypWantProduct"],
        ),
        (
          "type A = (rec b -> A)..^o^ in 1",
          ["Invalid label: BadToken", "Type variable: TypWantProduct"],
        ),
        ("type A = (a=Int, b=A)..? in 1", []),
        ("type A = A..? in 1", ["Type variable: TypWantProduct"]),
        ("type A = rec R -> R..b in 1", ["Type variable: TypWantProduct"]),
        (
          "let y : (rec b -> b..x) = true in y + 1",
          ["Type variable: TypWantProduct"],
        ),
        ("type A = rec R -> (b=Int, c=R..b) in 1", []),
        ("type A = rec X -> A..b in 1", ["Type variable: TypWantProduct"]),
        (
          "type A = (rec R -> (b=(c=A..d,e=R..b)))..b in 1",
          ["Label: InvalidLabel"],
        ),
        ("type A = (rec R -> (b=(c=?,e=R..b,f=A..d)))..b..c in 1", []),
        ("type A = (rec R -> (b=(c=?,e=R..b)))..b..c in 1", []),
        /* The selected field needs R, not A. */
        ("type A = (rec R -> (b=(c=R..b,e=A)))..b..c in 1", []),
      ],
    ),
    Alcotest.test_case(
      "The error names the written operand of the projection", `Quick, () =>
      Alcotest.(check(list(string)))(
        "deferred operand",
        [
          "Expected a signature or tuple type, found type A(s, _)(t)",
          "Module Nope is not bound",
        ],
        messages(
          statics(parse_exp("type A(s,t) = (A(s,_)(t)..b ... Nope.c) in 1")),
        ),
      )
    ),
    check_type_errors(
      "A recursive field can take the type of another",
      [
        (
          "type A = (rec R -> (b=(c=A..d, e=R..b)))..b..c in 1",
          ["Type variable: TypWantProduct"],
        ),
        (
          "type A = (a=A..b, b=Int) in let x : A..a = true in x",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "type A = (a=A..b, b=Int) in let x : A..a = true in x + 1",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "type A(t) = (a=A(t)..b, b=t) in true : A(Int)..a",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "true : (rec R -> (a=R..b, b=Int))..a",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "module M = { type A = (a=A..b, b=Int) } in type T = M.A in true : T..a",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "type A = (a=A..b) ... (b=Int) in true : A..a",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "type A = (a=A..a) in let x : A..a = true in x + 1",
          ["Tuple projection: TypEntryDependsOnItself"],
        ),
        (
          "type A = (a=A..a) ... (b=Int) in true : A..a",
          ["Tuple projection: TypEntryDependsOnItself"],
        ),
      ],
    ),
    check_type_errors(
      "Recursion through a sibling, nested projections and growing arguments",
      [
        (
          "let x : (rec Self -> (x=Int,y=Self..x(Int)))..y = ? in let y : Int = x in 0",
          ["Type parameter application: TypParamApplyNonArrowKind"],
        ),
        (
          "type A = (x=Int,y=A..x(Int)) in let x : A..y = ? in let y : Int = x in 0",
          ["Type parameter application: TypParamApplyNonArrowKind"],
        ),
        (
          "type A = (a=A..b,b=A..c,c=A..a) in true : A..a",
          ["Tuple projection: TypEntryDependsOnItself"],
        ),
        (
          "type A = (a=A..b,b=A..a) in true : A..a",
          ["Tuple projection: TypEntryDependsOnItself"],
        ),
        (
          "type Id(t) = t in type A = (a=Id((A ... (b=Int))..a)) in true : A..a",
          ["Tuple projection: TypEntryDependsOnItself"],
        ),
        (
          "type A = (a=A ... (b=Int), A ... (b=Int)) in true : A..a..b",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "type A(t) = (A([t]) ... (c=Bool), x=t) in let v : A(Int) ... (d=Bool) = (true, 1, true) in v",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "type A = (a=(A ... (b=Int))..a) in true : A..a",
          ["Tuple projection: TypEntryDependsOnItself"],
        ),
        (
          "type A = (a=(x=A..a..x)) in true : A..a..x",
          ["Tuple projection: TypEntryDependsOnItself"],
        ),
        ("type A = (a=A..b,b=[A..a]) in [] : A..a", []),
        ("type A = (a=A..b,b=[A..a]) in [] : A..b", []),
        (
          "type A = (a=A..b..x,b=(x=A..a)) in true : A..a",
          ["Tuple projection: TypEntryDependsOnItself"],
        ),
        (
          "type A = rec R -> abs t -> (x=Int,y=A(t)..x,z=[R(t)]) in 1 : A(Int)..y",
          [],
        ),
        (
          "type A(t) = abs u -> (x=u, y=A(t)(u)..x) in true : A(Bool)(Int)..y",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "type A = (a=A..b,b=A..c,c=Int) in true : A..a",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "type A = (a=[A..b],b=Int) in [true] : A..a",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "type A(t) = (a=A([t])..b,b=t) in [true] : A(Int)..a",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "type A(t) = (a=A(t)..b,b=t) in true : A(A(Int)..a)..a",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "type A(t) = (a=A([t])..a) in 0 : A(Int)..a",
          ["Tuple projection: TypEntryDependsOnItself"],
        ),
        (
          "type A(t) = (a=A(A(t)..a)..b,b=t) in let x : A(Int)..a = true in x + 1",
          ["Tuple projection: TypEntryDependsOnItself"],
        ),
        (
          "type B(u) = (x=u,rest=[B(u)]) in type A = (a=B(A..a)..x) in let v : A..a = true in v + 1",
          ["Tuple projection: TypEntryDependsOnItself"],
        ),
        (
          "type A(t) = (x=rec S -> t,y=A(A(t)..y)..x) in let v : A(Int)..y = true in v + 1",
          ["Tuple projection: TypEntryDependsOnItself"],
        ),
        (
          "type A(t) = (b=(rec B -> (x=t,rest=[B]))..x,a=A([A(t)..a])..b) in [] : A(Int)..a",
          [],
        ),
        (
          "type A(t) = (b=(rec B -> (x=t,rest=[B]))..x,a=A(A(t)..a)..b) in let v : A(Int)..a = true in v + 1",
          ["Tuple projection: TypEntryDependsOnItself"],
        ),
        (
          "type A(t) = (b=(rec B -> (x=rec S -> t,rest=[B]))..x,a=A(A(t)..a)..b) in let v : A(Int)..a = true in v + 1",
          ["Tuple projection: TypEntryDependsOnItself"],
        ),
        (
          "type A(t) = (b=rec B -> (x=t,rest=[B]),a=A(A(t)..a)..b..x) in let v : A(Int)..a = true in v + 1",
          ["Tuple projection: TypEntryDependsOnItself"],
        ),
        (
          "type B(u) = (x=(rec C -> (y=u,r=[C]))..y,r=[B(u)]) in type A = (a=B(A..a)..x) in let v : A..a = true in v + 1",
          ["Tuple projection: TypEntryDependsOnItself"],
        ),
        (
          "type A = (a=(x=A..a..y,y=Int)) in true : A..a..x",
          ["Boolean literal: ExpectationMismatch"],
        ),
        (
          "type A = (a=A ... (b=Int)) in true : A..a..b",
          ["Boolean literal: ExpectationMismatch"],
        ),
      ],
    ),
    Test_Statics_EmbeddedTypes.evaluates_to(
      "Arithmetic at the type of another entry",
      "4",
      "type A = (a=A..b, b=Int) in let x : A..a = 3 in x + 1",
    ),
    Alcotest.test_case("A circular entry is named", `Quick, () =>
      Alcotest.(check(list(string)))(
        "A..a",
        ["The type of entry A..a depends on itself"],
        messages(statics(parse_exp("type A = (a=A..a) in true : A..a"))),
      )
    ),
    Alcotest.test_case(
      "The inspector explains a use of the entry",
      `Quick,
      () => {
        let at_use = (def, check) => {
          let m = statics(parse_exp("type A = " ++ def ++ " in 1 : A..a"));
          types_in(m)
          |> List.exists(~f=(info: Info.typ) =>
               String.equal(Typ.pretty_print(info.user_term), "A..a")
               && check(info.message)
             );
        };
        Alcotest.(check(bool))(
          "A..a is equal to Int",
          true,
          at_use(
            "(a=A..b,b=Int)",
            fun
            | Some(
                Message.TypOk(WHNormalizedTo({ whnormalized: lazy(ty), _ })),
              ) =>
              switch (Typ.written_term(ty)) {
              | Atom(Int) => true
              | _ => false
              }
            /* Only the resolved entry explains this use. */
            | _ => false,
          ),
        );
        Alcotest.(check(bool))(
          "A..a depends on itself",
          true,
          at_use(
            "(a=A..a)",
            fun
            | Some(
                Message.TypOk(TypeUnderdetermined(EntryDependsOnItself(t))),
              ) =>
              String.equal(Typ.pretty_print(t), "A..a")
            /* An error on the definition alone would leave this use unexplained. */
            | _ => false,
          ),
        );
      },
    ),
    Alcotest.test_case(
      "Meeting an extended recursive record does not leak positional labels",
      `Quick,
      () => {
        let check = (name, src, expected) =>
          Alcotest.(check(list(string)))(
            name,
            expected,
            messages(
              statics(Test_Statics_ParameterizedTypes.parse_menhir_exp(src)),
            ),
          );
        check(
          "if branches",
          "type A = (A ... (b = Int), x = Int) in let p : A ... (c = Bool) = ? in let q : (?, x = Int, c = Bool) = ? in let v = if true then p else q in v + 1",
          ["Expecting type Int but got inconsistent type A ... (c=Bool)"],
        );
        check(
          "list elements",
          "type A = (A..x, x = Int) in let p : A ... (c = Bool) = ? in let q : (?, x = Int, c = Bool) = ? in let v = [p, q] in v + 1",
          [
            "Expecting type Int but got inconsistent type [(A..x, x=Int, c=Bool)]",
          ],
        );
        check(
          "through alias",
          "type A = (A..x, x = ?) in type E = A ... (c = Bool) in let p : E = ? in let q : (?, x = Int, c = Bool) = ? in let v = if true then p else q in v + 1",
          [
            "Expecting type Int but got inconsistent type (A..x, x=Int, c=Bool)",
          ],
        );
      },
    ),
    Alcotest.test_case(
      "A rejected type function leaves no arrow kind on the enclosing rec",
      `Quick,
      () => {
        let m =
          statics(
            parse_exp(
              "let x : (rec R -> (rec S -> abs a -> S), Int) = ? in 0",
            ),
          );
        Alcotest.(check(list(string)))(
          "only the inner definition is rejected",
          [
            "Parenthesized type: TypOnlyItself",
            "Recursive type: TypOnlyItself",
          ],
          Test_Statics_AlphaRenaming.errors_in(m),
        );
        List.iter(types_in(m), ~f=info => ignore(check_recorded(m, info)));
      },
    ),
    fully_consistent_typecheck(
      ~normalize=true,
      "An extended tuple shares its labels but takes each call's argument",
      "type A(t) = (x=A([t])..y) ... (y=t) in ((?:A(Int)..x), (?:A(Bool)..x))",
      Some(parse_typ("([Int], [Bool])")),
    ),
    extension_is_explained,
    Alcotest.test_case(
      "Returning a family through a recursive binder preserves its arguments",
      `Quick,
      () => {
        let (ctx, a, b) =
          Test_Statics_TypeEquality.pair_of(
            "type F(t) = [(rec R -> F)(Int)] in type G(t) = [G(Bool)] in let x : (F(Int), G(Int)) = ? in 0",
          );
        Alcotest.(check(bool))(
          "unused argument",
          true,
          same_type(ctx, a, b),
        );
      },
    ),
    repeated_fields,
  ],
);
