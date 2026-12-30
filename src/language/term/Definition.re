module Typ = TermBase.Typ;

/* The types are described in the interface. */
[@deriving eq]
type unknown =
  | Around(int, int)
  | Self_around(int)
  | Self_outside(int)
  | New(int);

type value =
  | Closure(closure)
  | Unknown_type(unknown)
  | Made(head)
and closure = {
  part: Part.t,
  env,
  mutable found: option(head),
  mutable needed: option((int, list(need))),
  mutable key: option((int, key)),
}
and env = list(frame)
and frame =
  | Args(array(value))
  | Self(path)
and head =
  | Unknown(TermBase.type_provenance)
  | Atom(Atom.cls)
  | DrvQuoteTy(DrvSort.t)
  | Label(string)
  | Variable(variable)
  | List(value)
  | Arrow(value, value)
  | Prod(Part.tuple(value))
  | Sum(ConstructorMap.ordered(value))
  | Abs(option(int), Part.t, env)
  | Poly(option(int), Part.t, env)
  | Sig(Part.signature, env)
  | Hidden(path, string)
  | Applied(head, list(value))
and variable =
  | Named(TyVar.t)
  | Unknown_var(unknown)
and path = {
  root,
  steps: list(step),
  typ: Lazy.t(option(value)),
  in_scope: bool,
  mutable needed_by: option((int, list(need))),
  mutable path_key: option((int, key)),
}
and root =
  | Module(TyVar.t)
  | The(unknown)
  | Literal(Atom.t)
  | Unfinished(TermBase.type_provenance)
  | Nobody
and step =
  | Field(string)
  | Argument(path)
  | Types(list(value))
and need = {
  what: needed,
  exact: bool,
}
and needed =
  | An_unknown(unknown)
  | A_name(TyVar.t)
and key = {
  id: int,
  vars: list(needed),
};

type written = {
  code: int,
  params: list(need),
  is: option(needed),
  grows: Lazy.t(bool),
};

type looked_for =
  | Head(Part.t)
  | Called(Part.definition)
  | Operand;

type facts = {
  mutable closed: option(value),
  mutable symbolic: option(value),
  mutable needs: option(list(need)),
  mutable written: option(written),
  mutable only_itself: bool,
};

type scope = {
  ctx: Ctx.t,
  casts: bool,
  known: ObjectTable.t(Part.t, facts),
};

type search = {
  mutable pass: int,
  mutable round: int,
  mutable settling: bool,
  mutable on_the_way: list(looked_for),
};
let search = {
  pass: 0,
  round: 0,
  settling: false,
  on_the_way: [],
};

let scope: (~casts: bool=?, Ctx.t) => scope = {
  let tables = () => (
    ObjectTable.create(): ObjectTable.t(Part.t, facts),
    ObjectTable.create(): ObjectTable.t(Part.t, facts),
  );
  let of_empty = tables();
  let of_scope = ObjectTable.create();
  (~casts=false, ctx) => {
    let (statics, dynamics) =
      switch (Ctx.normal_scope(ctx)) {
      | [] => of_empty
      | [_, ..._] as entries =>
        ObjectTable.find_or_add(of_scope, entries, tables)
      };
    {
      ctx,
      casts,
      known: casts ? dynamics : statics,
    };
  };
};

/* What is found in the entries of a ctx from one on ([Ctx.scope_of]): of a part,
   and of the module that this one binds. */
type found = {
  of_part: ObjectTable.t(Part.t, facts),
  mutable module_: option(path),
};
let found_in: (scope, list(TyVar.t)) => found = {
  let make = () => {
    of_part: ObjectTable.create(),
    module_: None,
  };
  let tables = () => (make(), ObjectTable.create());
  let (statics, dynamics) = (tables(), tables());
  ({ ctx, casts, _ }, names) => {
    let (without_names, of_entries) = casts ? dynamics : statics;
    switch (Ctx.scope_of(ctx, names)) {
    | [] => without_names
    | [_, ..._] as entries =>
      ObjectTable.find_or_add(of_entries, entries, make)
    };
  };
};

/* VALID for as long as the names in the part mean the same. So a definition in a
   chain is gone through once, and not again for each line below it. */
let facts = (s, part: Part.t): facts =>
  ObjectTable.find_or_add(s.known, part, () =>
    ObjectTable.find_or_add(
      found_in(s, TypWalk.free_vars(part.typ)).of_part, part, () =>
      {
        closed: None,
        symbolic: None,
        needs: None,
        written: None,
        only_itself: false,
      }
    )
  );

let unknown: head = Unknown(Internal);

/* A variable, or an abstract type, whose definition nobody says. */
let is_variable =
  fun
  | Variable(_)
  | Hidden(_)
  | Applied(_) => true
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | List(_)
  | Arrow(_)
  | Prod(_)
  | Sum(_)
  | Abs(_)
  | Poly(_)
  | Sig(_) => false;

let closure = (part, env) =>
  Closure({
    part,
    env,
    found: None,
    needed: None,
    key: None,
  });

/* [part] with [env] for the names in it, or what it only names. */
let value = (s, part: Part.t, env: env): value =>
  switch (part.form, part.around) {
  | (Param(up, i), _) =>
    switch (List.nth(env, up)) {
    | Some(Args(args)) when i < Array.length(args) => args[i]
    | Some(Args(_) | Self(_))
    | None => Part.impossible("a parameter without its binder")
    }
  | (_, []) =>
    let facts = facts(s, part);
    switch (facts.closed) {
    | Some(v) => v
    | None =>
      let v = closure(part, []);
      facts.closed = Some(v);
      v;
    };
  | (_, [_, ..._]) => closure(part, env)
  };

let of_typ = (s, ty: Typ.t) => value(s, Part.of_typ(ty), []);

let at_root = (~in_scope=true, root, typ) => {
  root,
  steps: [],
  typ,
  in_scope,
  needed_by: None,
  path_key: None,
};
/* What stands for the binders around a part, where nothing is known of them. */
let around = (s, part: Part.t): env => {
  let rec go = (up, binders: list(Part.binder)): env =>
    switch (binders) {
    | [] => []
    | [Params(n), ...rest] => [
        Args(Array.init(n, ~f=i => Unknown_type(Around(up, i)))),
        ...go(up + 1, rest),
      ]
    | [Members(signature), ...rest] =>
      let rest = go(up + 1, rest);
      [
        Self(
          at_root(
            The(Self_around(up)),
            lazy(Some(value(s, Lazy.force(signature), rest))),
          ),
        ),
        ...rest,
      ];
    };
  go(0, part.around);
};

/* A part with nothing known of the names in it. */
let symbolic = (s, part: Part.t): value => {
  let facts = facts(s, part);
  switch (facts.symbolic) {
  | Some(v) => v
  | None =>
    let v = closure(part, around(s, part));
    facts.symbolic = Some(v);
    v;
  };
};

let step_into = (p: path, step, typ) => {
  root: p.root,
  steps: [step, ...p.steps],
  typ,
  in_scope:
    p.in_scope
    && (
      switch (step) {
      | Argument(q) => q.in_scope
      | Field(_)
      | Types(_) => true
      }
    ),
  needed_by: None,
  path_key: None,
};

/* A definition of its head is another part, or an argument, which the caller
   can have still to look at. */
type outcome =
  | Done(head)
  | Is(value);

/* [part] is needed for its own head. Each definition on the way around that was
   come to by its name is not contractive. If it goes through what an `..l` is
   of, as in `type A = A..x`, the error is there: it has no such entry. */
let not_contractive = (s, part: Part.t) => {
  let around =
    List.take_while(
      search.on_the_way,
      ~f=
        fun
        | Head(p) => !phys_equal(p, part)
        | Called(_)
        | Operand => true,
    );
  let is_operand =
    fun
    | Operand => true
    | Head(_)
    | Called(_) => false;
  if (!List.exists(around, ~f=is_operand)) {
    List.iter(
      around,
      ~f=
        fun
        | Called({ body, _ }) =>
          facts(s, Lazy.force(body)).only_itself = true
        | Head(_)
        | Operand => (),
    );
  };
};
/* [f] on the way through [step]. Of what [f] was for, an operand leaves nothing
   behind. A head leaves the definitions that it came by: a call needs its
   function and then the body of that. The heads among them are found, and no
   search ends at one: a part whose head is still looked for ([busy]) is not
   looked for again, so the last [Head] of it is the one that waits. */
let through = (step, f) => {
  let before = search.on_the_way;
  search.on_the_way = [step, ...before];
  let after = () =>
    switch (step, before) {
    | (Head(_), [_, ..._]) => ()
    | (Head(_), [])
    | (Operand | Called(_), _) => search.on_the_way = before
    };
  Exn.protect(~f, ~finally=after);
};

/* RULE. `τ ⇓ ω`: reduce until no rule applies at the head,

     D(σ̄) → τ[σ̄/ā]     (λā.τ)(σ̄) → τ[σ̄/ā]     (…, l=τ, …)..l → τ
     Σ..l → D(…, ·) for a type l, else the type of the module l, · for ζ
     (…, l=τ, …) ⊕ (…, l=τ′, …) → (…, l=τ′, …), all other entries of both

   and `P.T` is its definition at P, if it has one.

   CONTRACTIVE. A part that is needed for its own head has none, and is `?`.
   Arguments do not matter for this, as `..l` never meets a variable. One is
   looked at only when the head of a body is a parameter ([Is]), and it is a
   part again. Then the body is done with, so it can be asked again inside of
   the argument, as in `Id(Id(a))`. So the parts whose head is being looked for
   ([busy]) are told by what is written, and there are finitely many: this ends.

   It ends on the way back too: an argument was made before the part that it is
   put in, and the names in it stand for what was made before it. */
let rec head_of = (s, v: value): head =>
  switch (v) {
  | Made(head) => head
  | Unknown_type(x) => Variable(Unknown_var(x))
  | Closure({ found: Some(head), _ }) => head
  | Closure({ part, env, _ } as c) =>
    let head =
      switch (find(s, part, env)) {
      | Done(head) => head
      | Is(v) => head_of(s, v)
      };
    c.found = Some(head);
    head;
  }
and find = (s, part: Part.t, env: env): outcome =>
  if (part.busy) {
    not_contractive(s, part);
    Done(unknown);
  } else {
    part.busy = true;
    Exn.protect(
      ~f=() => through(Head(part), () => reduce(s, part, env)),
      ~finally=() => part.busy = false,
    );
  }
/* What [v] is, found inside of the part that it was put in, or, if it is put
   in from outside, for whoever asked for that part. */
and inside = (s, env: env, v: value): outcome => {
  let is_from_outside =
    List.exists(
      env,
      ~f=
        fun
        | Args(args) => Array.exists(args, ~f=phys_equal(v))
        | Self(_) => false,
    );
  if (is_from_outside) {
    Is(v);
  } else {
    switch (v) {
    | Closure({ found: None, part, env: own, _ } as c) =>
      switch (find(s, part, own)) {
      | Done(head) =>
        c.found = Some(head);
        Done(head);
      | Is(v) => inside(s, env, v)
      }
    | Closure({ found: Some(_), _ })
    | Unknown_type(_)
    | Made(_) => Done(head_of(s, v))
    };
  };
}
and body = (s, up, d: Part.definition, env: env): outcome =>
  switch (find(s, Lazy.force(d.body), List.drop(env, up))) {
  | Done(_) as head => head
  | Is(v) => inside(s, env, v)
  }
/* How many types it takes, by its kind; None if that is not known. */
and arity = (s, head): option(int) =>
  switch (head) {
  | Variable(Named(x)) =>
    switch (Ctx.lookup_tvar_typ_kind(s.ctx, x)) {
    | Some(Arrow(params, _)) => Some(List.length(params))
    | Some(Type) => Some(0)
    | Some(Unknown)
    | None => None
    }
  | Hidden(p, name) =>
    switch (
      Option.bind(signature_at(s, p), ~f=((signature, _)) =>
        Part.type_member(signature, name)
      )
    ) {
    | Some(Abstract(n)) => Some(n)
    /* A signature that is not in the type (Outside), or that lacks it. */
    | Some(Value(_) | Manifest(_))
    | None => None
    }
  | Unknown(_) => None
  /* Parameters and results have kind `*`, and only [Abs] is a function else. */
  | _ => Some(0)
  }
and reduce = (s, part: Part.t, env: env): outcome => {
  let here = part => value(s, part, env);
  let whole = part =>
    switch (find(s, part, env)) {
    | Done(head) => head
    | Is(v) => head_of(s, v)
    };
  /* An operand of `..l` or an extension may not reduce to a type variable (§1).
     That is an error where it is written (Mark.TypWantProduct),
     and it is `?` there, at whatever arguments. What is written
     leads through no part that it does not lead through at arguments. */
  let operand = (part: Part.t) =>
    through(Operand, () =>
      is_variable(head_of(s, symbolic(s, part))) ? unknown : whole(part)
    );
  switch (part.form) {
  | Unknown(p) => Done(Unknown(p))
  | Atom(c) => Done(Atom(c))
  | DrvQuoteTy(q) => Done(DrvQuoteTy(q))
  | Label(l) => Done(Label(l))
  | List(ty) => Done(List(here(ty)))
  | Arrow(a, b) => Done(Arrow(here(a), here(b)))
  | Prod(entries) => Done(Prod(Part.map_tuple(entries, ~f=here)))
  | Sum(ctrs) => Done(Sum(ConstructorMap.map_preserving(here, ctrs)))
  | Abs(n, body) => Done(Abs(n, body, env))
  | Poly(n, body) => Done(Poly(n, body, env))
  | Sig(signature) => Done(Sig(signature, env))
  | Param(_) => Is(here(part))
  | Name(x) =>
    switch (Ctx.lookup_tvar(s.ctx, x)) {
    | Some(Singleton(ty)) =>
      switch (find(s, Part.of_typ(ty), [])) {
      | Done(_) as head => head
      | Is(v) => inside(s, env, v)
      }
    | Some(Abstract | Called(_)) => Done(Variable(Named(x)))
    /* It is not in scope: an error where it is written (Mark.TypFreeTypeVariable).
       A program that runs has no aliases, and its casts to them do nothing. */
    | None => Done(unknown)
    }
  | Rec(d) => body(s, 0, d, env)
  | Again(up, d) =>
    search.on_the_way = [Called(d), ...search.on_the_way];
    body(s, up, d, env);
  | Own(up, name) =>
    switch (List.nth(env, up)) {
    | Some(Self(p)) =>
      switch (signature_at(s, p)) {
      /* It was left out of the signature that still names it (Part.form). */
      | Some((signature, _))
          when Option.is_none(Part.type_member(signature, name)) =>
        Done(Hidden(p, name))
      | Some(_)
      | None => member(s, env, p, name)
      }
    | Some(Args(_))
    | None => Part.impossible("a member without its signature")
    }
  /* What its signature says is not known. */
  | Outside(up, TypeRoot(name) | ValueRoot(name)) =>
    Done(Hidden(at_root(The(Self_outside(up)), lazy(None)), name))
  | Apply(fn, args) =>
    let fn = whole(fn);
    let args = List.map(args, ~f=here);
    switch (apply(fn, args)) {
    | Some((body, own)) =>
      switch (find(s, body, own)) {
      | Done(_) as head => head
      | Is(v) => inside(s, env, v)
      }
    | None
        when
          is_variable(fn)
          && Option.for_all(arity(s, fn), ~f=n => n == List.length(args)) =>
      Done(Applied(fn, args))
    /* No type function, or one that takes another number of types: an error
       at the application (Mark.TypParamApplyNonArrowKind). */
    | None => Done(unknown)
    };
  | Project(e, name) =>
    switch (entry(s, operand(e), name)) {
    | Some(v) => inside(s, env, v)
    /* It has no such entry, which is an error at the name
       (Mark.TypDotOnType). */
    | None => Done(unknown)
    }
  | Extend(a, b) =>
    switch (operand(a), operand(b)) {
    | (Prod({ entries: left, _ }), Prod({ entries: right, _ })) =>
      switch (extension(Lazy.force(left), Lazy.force(right))) {
      | Some(entries) => Done(Prod(Part.tuple(entries)))
      /* A label that is a hole could be one of the other's. */
      | None => Done(unknown)
      }
    /* Only tuples extend each other: an error where it is written
       (Mark.TypWantProduct). */
    | _ => Done(unknown)
    }
  | Member(p, name) =>
    let p = path(s, p, env);
    member(s, env, p, name);
  | Type_of(p) =>
    switch (Lazy.force(path(s, p, env).typ)) {
    | Some(v) => inside(s, env, v)
    /* The value is not in scope, or it is applied and is no function. The
       error is where it is written. */
    | None => Done(unknown)
    }
  };
}
/* The body of a type function, and what the names in it stand for. */
and apply = (fn: head, args): option((Part.t, env)) =>
  switch (fn) {
  | Abs(Some(n), body, env) when n == List.length(args) =>
    Some((body, [Args(Array.of_list(args)), ...env]))
  | _ => None
  }
/* An entry of a tuple, or what `..` finds in a signature: the type of that
   name first. */
and entry = (s, e: head, name): option(value) =>
  switch (e) {
  | Prod({ named, is_open, _ }) =>
    switch (named(name)) {
    | Some(v) => Some(v)
    | None => Lazy.force(is_open) ? Some(Made(unknown)) : None
    }
  | Sig(signature, env) =>
    let nobody = at_root(Nobody, lazy(Some(Made(e))));
    let inside = [Self(nobody), ...env];
    switch (Part.type_member(signature, name)) {
    | Some(Manifest({ body, _ })) =>
      Some(value(s, Lazy.force(body), inside))
    /* An error at the name: only a module has this type (Mark.HiddenType). */
    | Some(Abstract(_)) => Some(Made(unknown))
    | Some(Value(_))
    | None =>
      Part.value_member(signature, name)
      |> Option.map(~f=ty => value(s, ty, inside))
    };
  | _ => None
  }
and extension = (left, right) => {
  let entries = List.map(~f=({ value, _ }: Part.entry(value)) => value);
  let is_open_entry = entry =>
    List.exists(left @ right, ~f=(e: Part.entry(value)) =>
      phys_equal(e.value, entry) && Part.is_open(e)
    );
  let (l, r) = (entries(left), entries(right));
  if (TupleEntry.extension_may_collide(~label_unknown=is_open_entry, l, r)) {
    None;
  } else {
    let entries =
      List.map(TupleEntry.extension(l, r), ~f=value =>
        {
          Part.value,
          closed: !is_open_entry(value),
        }
      );
    Some(
      switch (entries) {
      | []
      | [_] => entries
      | [_, _, ..._] =>
        List.map(entries, ~f=({ value, closed }) =>
          TupleEntry.is_explicit_nonlabel(value)
            ? {
              Part.value: Unlabeled(TupleEntry.value(value)),
              closed: true,
            }
            : {
              value,
              closed,
            }
        )
      },
    );
  };
}
and type_at = (s, p: path): option(head) =>
  through(Operand, () => Option.map(Lazy.force(p.typ), ~f=head_of(s)))
/* The signature of the module at [p], read there. */
and signature_at = (s, p: path): option((Part.signature, env)) =>
  switch (type_at(s, p)) {
  | Some(Sig(signature, env)) => Some((signature, [Self(p), ...env]))
  | Some(_)
  | None => None
  }
/* `P.T`: as the signature of P defines it, or an abstract type of P. */
and member = (s, env, p: path, name): outcome =>
  switch (signature_at(s, p)) {
  | Some((signature, own)) =>
    switch (Part.type_member(signature, name)) {
    | Some(Manifest({ body, _ })) =>
      switch (find(s, Lazy.force(body), own)) {
      | Done(_) as head => head
      | Is(v) => inside(s, env, v)
      }
    | Some(Abstract(_)) =>
      switch (p) {
      | { root: Nobody, steps: [], _ } => Done(unknown)
      /* A type that names a module out of its scope is an error where that
         ends (Mark.HiddenType). */
      | _ => Done(p.in_scope ? Hidden(p, name) : unknown)
      }
    /* `M.T` says that M has no type T (Mark.ModuleTypeMemberNotFound). */
    | Some(Value(_))
    | None => Done(unknown)
    }
  | None =>
    switch (p.root, type_at(s, p)) {
    /* A signature that is not in the type (Outside). */
    | (The(_), None) => Done(Hidden(p, name))
    /* It is no module, or not in scope: an error where it is written
       (Mark.TypWantModule). */
    | (_, Some(_) | None) => Done(unknown)
    }
  }
/* A path by its first name. One object of it is read once. */
and path = (s, p: Part.path, env: env): path => {
  let known = typ => lazy(Some(typ));
  let part = part => value(s, part, env);
  let seen = lazy(ObjectTable.create());
  let rec argument = p =>
    ObjectTable.find_or_add(Lazy.force(seen), p, () => read(p))
  and read = (p: Part.path) =>
    switch (p) {
    | Root(x) => module_named(s, x)
    | Literal(a) => at_root(Literal(a), lazy(None))
    | Unfinished(p) => at_root(Unfinished(p), known(Made(Unknown(p))))
    | Sibling(up, name) =>
      switch (List.nth(env, up)) {
      | Some(Self(p)) => field(s, p, name)
      | Some(Args(_))
      | None => Part.impossible("a module without its signature")
      }
    | Select(p, name) => field(s, read(p), name)
    | Narrow(p, signature) => {
        ...read(p),
        typ: known(part(signature)),
      }
    | Call(f, x) =>
      let f = read(f);
      step_into(
        f,
        Argument(argument(x)),
        lazy(
          switch (type_at(s, f)) {
          | Some(Arrow(_, result)) => Some(result)
          | Some(Unknown(_) as head) => Some(Made(head))
          | Some(_)
          | None => None
          }
        ),
      );
    | Instantiate(p, args) =>
      let p = read(p);
      let args = List.map(args, ~f=part);
      step_into(
        p,
        Types(args),
        lazy(
          switch (type_at(s, p)) {
          | Some(Poly(Some(n), body, env)) when n == List.length(args) =>
            Some(value(s, body, [Args(Array.of_list(args)), ...env]))
          | Some(Unknown(_) as head) => Some(Made(head))
          | Some(_)
          | None => None
          }
        ),
      );
    };
  read(p);
}
/* The module [x], or the one that it is a second name of. */
and module_named = (s, x) =>
  switch (Ctx.lookup_var_named(s.ctx, x)) {
  | None => at_root(~in_scope=false, Module(x), lazy(None))
  | Some({ typ, stands_for, _ }) =>
    let found = found_in(s, [x]);
    switch (found.module_) {
    | Some(p) => p
    | None =>
      let p =
        at_root(Module(x), lazy(None))
        |> by_first_name(s, stands_for, lazy(Some(of_typ(s, typ))));
      found.module_ = Some(p);
      p;
    };
  }
/* [p], or the path that it is a second name of. */
and by_first_name = (s, stands_for, typ, p: path): path => {
  ...Option.bind(stands_for, ~f=path_of_typ(s)) |> Option.value(~default=p),
  typ,
}
and path_of_typ = (s, ty: Typ.t) =>
  switch (Part.of_typ(ty)) {
  /* A context has a path as a type. */
  | { form: Type_of(p), _ } => Some(path(s, p, []))
  | { form: Name(x), _ } => Some(module_named(s, x))
  | _ => None
  }
and field = (s, p: path, name) => {
  let typ =
    lazy(
      switch (signature_at(s, p)) {
      | Some((signature, env)) =>
        switch (Part.value_member(signature, name)) {
        | Some(ty) => Some(value(s, ty, env))
        /* `M.m` says that M has no m (Mark.ModuleMemberNotFound). */
        | None => Some(Made(unknown))
        }
      | None =>
        switch (type_at(s, p)) {
        | Some(Unknown(_) as head) => Some(Made(head))
        | Some(_)
        | None => None
        }
      }
    );
  let it = step_into(p, Field(name), typ);
  by_first_name(s, first_name_of(s, it), typ, it);
}
/* What the context notes for a member as another module, `P.I` for A after
   `module P = { module I = A }`. */
and first_name_of = (s, { root, steps, _ }: path): option(Typ.t) => {
  let names =
    List.map(
      steps,
      ~f=
        fun
        | Field(name) => Some(name)
        | Argument(_)
        | Types(_) => None,
    )
    |> Option.all;
  let rec is = (p: Part.path, x, names) =>
    switch (p, names) {
    | (Root(y), []) => TyVar.equal(x, y)
    | (Select(p, l), [name, ...names]) =>
      String.equal(l, name) && is(p, x, names)
    /* No other path is noted. */
    | _ => false
    };
  switch (root, names) {
  | (Module(x), Some(names)) =>
    Option.bind(Ctx.lookup_var_named(s.ctx, x), ~f=({ member_aliases, _ }) =>
      List.find_map(member_aliases, ~f=((second, first)) =>
        switch (Part.of_typ(second)) {
        | { form: Type_of(p), _ } when is(p, x, names) => Some(first)
        | _ => None
        }
      )
    )
  | (Module(_), None)
  | (The(_) | Literal(_) | Unfinished(_) | Nobody, _) => None
  };
};

let equal_needed = (a, b) =>
  switch (a, b) {
  | (An_unknown(a), An_unknown(b)) => equal_unknown(a, b)
  | (A_name(a), A_name(b)) => TyVar.equal(a, b)
  | (An_unknown(_), A_name(_))
  | (A_name(_), An_unknown(_)) => false
  };
let equal_key = (a: key, b: key) =>
  a.id == b.id && List.equal(equal_needed, a.vars, b.vars);
let add = (needs, need) =>
  switch (
    List.find(needs, ~f=({ what, _ }) => equal_needed(what, need.what))
  ) {
  | None => [need, ...needs]
  | Some({ exact, _ }) when exact || !need.exact => needs
  | Some(old) => [need, ...List.filter(needs, ~f=n => !phys_equal(n, old))]
  };
/* The pass of an answer that no pass will change. */
let for_good = 0;
let exactly =
  List.map(~f=need =>
    {
      ...need,
      exact: true,
    }
  );

/* A part of a head. */
type child =
  | Value(value)
  /* In a path, where a `?` is a constant. */
  | In_a_path(value)
  | An_argument(path)
  | Variable_of(need)
  /* Under a binder of the head. */
  | Under(Part.t, env)
  /* What a hole of a signature could name. */
  | In_a_hole(Part.t, env);

/* No other text goes on as this one ends. */
let quoted = name => Int.to_string(String.length(name)) ++ ":" ++ name;

/* What a path is but for what goes into it and its root, and these. */
let parts_of_path = ({ root, steps, _ }: path): (string, list(child)) => {
  let rooted = what => (
    "x",
    [
      Variable_of({
        what,
        exact: true,
      }),
    ],
  );
  let (text, parts) =
    switch (root) {
    | Module(x) => rooted(A_name(x))
    | The(x) => rooted(An_unknown(x))
    | Literal(a) => ("l" ++ quoted(Atom.show(a)), [])
    | Unfinished(_) => ("?", [])
    | Nobody => ("n", [])
    };
  let of_step = step =>
    switch (step) {
    | Field(name) => ("." ++ quoted(name), [])
    | Argument(p) => ("()", [An_argument(p)])
    | Types(args) => (
        "@" ++ Int.to_string(List.length(args)),
        List.map(args, ~f=v => In_a_path(v)),
      )
    };
  let steps = List.rev_map(steps, ~f=of_step);
  (
    String.concat([text, ...List.map(steps, ~f=fst)]),
    List.concat([parts, ...List.map(steps, ~f=snd)]),
  );
};

let binder_text =
  fun
  | None => "?"
  | Some(n) => Int.to_string(n);

/* The members of a signature in one order, whatever order they have. The first
   of a name is the member. */
let in_one_order = (members: list((string, Part.member))) =>
  List.map(members, ~f=((name, member)) =>
    ((Part.is_value(member) ? "." : "=") ++ name, member)
  )
  |> String.Map.of_alist_reduce(~f=(first, _) => first)
  |> Map.to_alist;

/* What a head is but for its parts and variables, and these, always in the same
   order. */
let rec parts_of = (s, head: head): (string, list(child)) =>
  switch (head) {
  | Unknown(_) => ("?", [])
  | Atom(c) => ("a" ++ Atom.show_cls(c), [])
  | DrvQuoteTy(q) => ("d" ++ DrvSort.show(q), [])
  | Label(l) => ("l" ++ quoted(l), [])
  | Variable(x) => (
      "x",
      [
        Variable_of({
          what:
            switch (x) {
            | Named(x) => A_name(x)
            | Unknown_var(x) => An_unknown(x)
            },
          exact: false,
        }),
      ],
    )
  | List(v) => ("[]", [Value(v)])
  | Arrow(a, b) => ("->", [Value(a), Value(b)])
  | Prod({ entries, _ }) =>
    let entries = Lazy.force(entries);
    let text = ({ value, closed }: Part.entry(value)) =>
      switch (value) {
      | Unlabeled(_) => closed ? "," : "?,"
      | Labeled(_, l, _) =>
        switch (Label.status(l)) {
        | Named(name) => quoted(name)
        | NoLabel => ","
        /* When it runs, one that is written at one place is one label. */
        | UnknownLabel => s.casts ? "=" ++ quoted(Label.show(l)) : "="
        }
      };
    (
      "p" ++ String.concat(List.map(entries, ~f=text)),
      List.map(entries, ~f=({ value, _ }) =>
        Value(TupleEntry.value(value))
      ),
    );
  | Sum(ctrs) =>
    let text_and_part = (
      fun
      | ConstructorMap.Variant(c, _, None) => (quoted(c), None)
      | Variant(c, _, Some(v)) => ("(" ++ quoted(c), Some(Value(v)))
      | BadEntry(v) => ("?", Some(Value(v)))
    );
    let ctrs =
      List.map(ctrs, ~f=text_and_part)
      |> List.stable_sort(~compare=((a, _), (b, _)) =>
           String.compare(a, b)
         );
    (
      "+" ++ String.concat(List.map(ctrs, ~f=fst)),
      List.filter_map(ctrs, ~f=snd),
    );
  | Abs(n, body, env) => ("abs" ++ binder_text(n), [Under(body, env)])
  | Poly(n, body, env) => ("poly" ++ binder_text(n), [Under(body, env)])
  | Sig({ members, holes, open_items }, env) =>
    let of_member = ((name, member: Part.member)) =>
      switch (member) {
      | Value(ty) => (quoted(name), [Under(ty, env)])
      | Manifest({ body, _ }) => (
          "d" ++ quoted(name),
          [Under(Lazy.force(body), env)],
        )
      | Abstract(n) => (Int.to_string(n) ++ "t" ++ quoted(name), [])
      };
    /* In a program a hole fits any members. When it runs, a cast can rely
       on one only where both types have it. */
    let of_item = ({ site, is_whole, mentions }: Part.open_item) => (
      Id.to_string(site) ++ Int.to_string(List.length(mentions)),
      List.map(mentions, ~f=ty =>
        is_whole ? In_a_hole(ty, env) : Under(ty, env)
      ),
    );
    let parts =
      List.map(in_one_order(members), ~f=of_member)
      @ (s.casts ? List.map(open_items, ~f=of_item) : []);
    (
      "{"
      ++ (holes.values ? "v" : "")
      ++ (holes.types ? "t" : "")
      ++ String.concat(List.map(parts, ~f=fst)),
      List.concat_map(parts, ~f=snd),
    );
  | Hidden(p, name) =>
    let (text, parts) = parts_of_path(p);
    ("T" ++ quoted(name) ++ text, parts);
  | Applied(fn, args) =>
    let (text, parts) = parts_of(s, fn);
    (
      "(" ++ text ++ ")" ++ Int.to_string(List.length(args)),
      parts @ List.map(args, ~f=v => Value(v)),
    );
  };

/* RULE. A name is needed in a type if it occurs in the tree that one gets by
   going on below each constructor, in the path of an abstract type too. This is
   the least set such that a constructor needs what its parts need, and a part
   at arguments what an argument needs that it needs itself.

   The sets are found together for all the parts that one leads to, from
   nothing, in passes until one adds nothing. There are finitely many parts and
   names, so this ends, and what it ends with is the least. A pass goes from the
   parts found last to the first, so that a chain of definitions takes one, and
   no part waits on the stack for another. */
let needs = (s, v: value): list(need) => {
  let so_far: Hashtbl.t(int, list(need)) = Hashtbl.create((module Int));
  let parts = ref([]);
  let changed = ref(false);
  let of_part = (part: Part.t): list(need) =>
    switch (facts(s, part).needs, Hashtbl.find(so_far, part.id)) {
    | (Some(needs), _)
    | (None, Some(needs)) => needs
    | (None, None) =>
      parts := [part, ...parts^];
      Hashtbl.set(so_far, ~key=part.id, ~data=[]);
      changed := true;
      [];
    };
  let named = what => [
    {
      what,
      exact: false,
    },
  ];
  let union = lists => List.fold(List.concat(lists), ~init=[], ~f=add);
  let rec of_value = v =>
    switch (v) {
    | Unknown_type(x) => named(An_unknown(x))
    | Made(head) => of_head(head)
    | Closure({ needed: Some((pass, needs)), _ })
        when pass == search.pass || pass == for_good => needs
    | Closure({ part, env, _ } as c) =>
      let needs = at(env, of_part(part));
      c.needed = Some((search.pass, needs));
      needs;
    }
  /* With what the names around a part stand for. */
  and at = (env, needs) =>
    List.map(needs, ~f=need =>
      switch (need.what) {
      | An_unknown(Around(up, i)) =>
        switch (List.nth(env, up)) {
        | Some(Args(args)) =>
          let needs = of_value(args[i]);
          need.exact ? exactly(needs) : needs;
        | Some(Self(_))
        | None => [need]
        }
      | An_unknown(Self_around(up)) =>
        switch (List.nth(env, up)) {
        | Some(Self(p)) => of_path(p)
        | Some(Args(_))
        | None => [need]
        }
      | An_unknown(New(_) | Self_outside(_))
      | A_name(_) => [need]
      }
    )
    |> union
  /* Under a binder, without what it binds. */
  and under = (part, env) =>
    List.filter_map(
      of_part(part),
      ~f=need => {
        let outside = what =>
          Some({
            ...need,
            what: An_unknown(what),
          });
        switch (need.what) {
        | An_unknown(Around(0, _) | Self_around(0)) => None
        | An_unknown(Around(up, i)) => outside(Around(up - 1, i))
        | An_unknown(Self_around(up)) => outside(Self_around(up - 1))
        | An_unknown(New(_) | Self_outside(_))
        | A_name(_) => Some(need)
        };
      },
    )
    |> at(env)
  and of_parts = parts =>
    List.map(
      parts,
      ~f=
        fun
        | Value(v) => of_value(v)
        | In_a_path(v) => exactly(of_value(v))
        | An_argument(p) => of_path(p)
        | Variable_of(need) => [need]
        | Under(part, env) => under(part, env)
        | In_a_hole(part, env) => exactly(under(part, env)),
    )
    |> union
  and of_head = head => of_parts(snd(parts_of(s, head)))
  and of_path = p =>
    switch (p.needed_by) {
    | Some((pass, needs)) when pass == search.pass => needs
    | Some(_)
    | None =>
      let needs = of_parts(snd(parts_of_path(p)));
      p.needed_by = Some((search.pass, needs));
      needs;
    };
  let rec settle = () => {
    search.pass = search.pass + 1;
    changed := false;
    let found = of_value(v);
    List.iter(
      parts^,
      ~f=part => {
        let before = Hashtbl.find_exn(so_far, part.id);
        let head = head_of(s, symbolic(s, part));
        let after = List.fold(of_head(head), ~init=before, ~f=add);
        if (!phys_equal(after, before)) {
          changed := true;
          Hashtbl.set(so_far, ~key=part.id, ~data=after);
        };
      },
    );
    changed^ ? settle() : found;
  };
  let found = settle();
  List.iter(parts^, ~f=part =>
    facts(s, part).needs = Hashtbl.find(so_far, part.id)
  );
  switch (v) {
  | Closure(c) => c.needed = Some((for_good, found))
  | Unknown_type(_)
  | Made(_) => ()
  };
  found;
};

/* A type function at a new type for each of its parameters, down to a type.
   [then_]: what is asked of it at the first [params], an entry `..l` for each
   name. As a parameter is a type and no function, one that comes to itself
   again on the way down, as `rec R -> abs a -> R`, takes parameters without an
   end. It has no kind, and [on_endless] is told. */
let at_new =
    (~on_endless=() => (), s, ~params=0, ~then_=[], v: value): (int, head) => {
  let rec go = (~opened=[], n, then_, head) =>
    switch (then_) {
    | [name, ...then_] when n >= params =>
      switch (entry(s, head, name)) {
      | Some(v) => go(~opened, n, then_, head_of(s, v))
      | None => (n, head)
      }
    | []
    | [_, ..._] =>
      switch (head) {
      | Abs(Some(_), { id, _ }, _)
          when List.mem(opened, id, ~equal=Int.equal) =>
        on_endless();
        (n, unknown);
      | Abs(Some(k), body, env) =>
        let args = Array.init(k, ~f=i => Unknown_type(New(n + i)));
        go(
          ~opened=[body.id, ...opened],
          n + k,
          then_,
          head_of(s, value(s, body, [Args(args), ...env])),
        );
      | _ => (n, head)
      }
    };
  go(0, then_, head_of(s, v));
};

let is_contractive = (ctx, ty: Typ.t): bool =>
  switch (Part.of_typ(ty)) {
  | { form: Rec({ body, _ }), _ } as part =>
    let s = scope(~casts=false, ctx);
    let of_body = facts(s, Lazy.force(body));
    let not_ = () => of_body.only_itself = true;
    ignore(at_new(~on_endless=not_, s, value(s, part, [])): (int, head));
    !of_body.only_itself;
  /* Only a definition comes back to itself. */
  | _ => true
  };

type use =
  | Idle
  | Compatible
  | Exact;

let uses_of_parameters = (~casts, ctx, ~params, ~entry, fn: Typ.t): list(use) => {
  let s = scope(~casts, ctx);
  let (n, head) = at_new(s, ~params, ~then_=entry, of_typ(s, fn));
  let needs = needs(s, Made(head));
  List.init(n, ~f=i =>
    switch (
      List.find(needs, ~f=({ what, _ }) =>
        equal_needed(what, An_unknown(New(i)))
      )
    ) {
    | None => Idle
    | Some({ exact: true, _ }) => Exact
    | Some({ exact: false, _ }) => Compatible
    }
  );
};
