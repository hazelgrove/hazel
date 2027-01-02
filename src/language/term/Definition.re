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
  mutable found: option(seen),
  mutable needed: option((int, list(need))),
  mutable key: option((int, key)),
  mutable typ: option((list(Ctx.entry), Typ.t)),
}
and seen = {
  head,
  at: value,
  calls: list(closure),
  stuck: option(stuck),
}
and stuck =
  | Needs_itself(need_of_itself)
  | Misapplied
and need_of_itself = {
  only_itself: list(Part.t),
  circle: list(Part.t),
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
  | Arrow(value, result_body)
  | Prod(Part.tuple(value))
  | Sum(ConstructorMap.ordered(value))
  | Abs(option(int), Part.t, env)
  | Poly(option(int), Part.t, env)
  | Sig(Part.signature, env)
  | Hidden(path, string)
  | Applied(head, list(value))
/* The result is closed over a path just as a signature member is. */
and result_body =
  | Independent(value)
  | At_argument(Part.t, env)
and variable =
  | Named(TyVar.t)
  | Unknown_var(unknown)
and path = {
  root,
  steps: list(step),
  typ: Lazy.t(option(value)),
  about: Known.t,
  /* Argument paths in scope in what is known of this result. */
  parameters: list((TyVar.t, path)),
  base: option(path),
  in_scope: bool,
  has_vectors: bool,
  called,
  known_as: option(Typ.t),
  mutable needed_by: option((int, list(need))),
  mutable open_: option(bool),
  mutable speaks_of_vectors: option(bool),
  mutable path_key: option((int, key)),
}
and called =
  | Itself(root)
  | Field_of(called, string)
  | Call_of(called, called)
  | Types_of(called, list(value))
  | View_of(called, value)
and root =
  | Module(TyVar.t)
  | Ended(Grammar.hidden(IdTagged.IdTag.t))
  | The(unknown)
  | Literal(Atom.t)
  | Tuple(list(TupleEntry.t(path)))
  | Unfinished(TermBase.type_provenance)
  | Nobody
and step =
  | Field(string)
  | Argument(path, Lazy.t(option(value)))
  | Types(list(value))
and need = {
  what: needed,
  exact: bool,
  given: bool,
  member: option(string),
}
and needed =
  | An_unknown(unknown)
  | A_name(TyVar.t)
  | Of_nobody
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

type at_args = {
  closures: ObjectTable.t(closure, at_args),
  mutable unknowns: list((unknown, at_args)),
  mutable made: option(value),
};

type facts = {
  mutable closed: option(value),
  mutable symbolic: option(value),
  at_args,
  mutable needs: option(list(need)),
  mutable written: option(written),
  /* The parts that it comes back to itself over, itself too. None of them if it does
     not. */
  mutable circle: option(Hash_set.t(int)),
  mutable parts_called: option(list(Part.t)),
};

type scope = {
  ctx: Ctx.t,
  casts: bool,
  /* What is known of the parts in this scope. It is asked for only for a part that has
     a name in it: to find the scope makes the index of the ctx. */
  known: Lazy.t(ObjectTable.t(Part.t, facts)),
  /* The same of the parts without a name, which mean the same in every scope. None
     for a part that has one. */
  nameless: ObjectTable.t(Part.t, option(facts)),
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
  let of_judgment = (~casts, (statics, dynamics)) =>
    casts ? dynamics : statics;
  let of_empty = tables();
  let nameless = (ObjectTable.create(), ObjectTable.create());
  let of_scope = ObjectTable.create();
  (~casts=false, ctx) => {
    ctx,
    casts,
    known:
      lazy(
        of_judgment(
          ~casts,
          switch (Ctx.normal_scope(ctx)) {
          | [] => of_empty
          | [_, ..._] as entries =>
            ObjectTable.find_or_add(of_scope, entries, tables)
          },
        )
      ),
    nameless: of_judgment(~casts, nameless),
  };
};

/* What is found in the entries of a ctx from one on ([Ctx.scope_of]): of a part, of
   a thing whose name has ended, which paths are the first names of their things
   already, and the module that this one binds. */
type found = {
  of_part: ObjectTable.t(Part.t, facts),
  first_names: ObjectTable.t(Typ.t, unit),
  of_ended: ObjectTable.t(Grammar.hidden(IdTagged.IdTag.t), path),
  mutable module_: option(path),
};
let found_in: (scope, list(TyVar.t)) => found = {
  let make = () => {
    of_part: ObjectTable.create(),
    first_names: ObjectTable.create(),
    of_ended: ObjectTable.create(),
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

let first_names = (s, path) =>
  found_in(s, TypWalk.free_vars(path)).first_names;

let no_args = (): at_args => {
  closures: ObjectTable.create(),
  unknowns: [],
  made: None,
};

let no_facts = () => {
  closed: None,
  symbolic: None,
  at_args: no_args(),
  needs: None,
  written: None,
  circle: None,
  parts_called: None,
};

/* VALID for as long as the names in the part mean the same: always, if it has none.
   So a definition in a chain is gone through once, and not again for each line below
   it. */
let facts = (s, part: Part.t): facts => {
  let names = () => TypWalk.free_vars(part.typ);
  switch (
    ObjectTable.find_or_add(s.nameless, part, () =>
      Option.some_if(List.is_empty(names()), no_facts())
    )
  ) {
  | Some(facts) => facts
  | None =>
    ObjectTable.find_or_add(Lazy.force(s.known), part, () =>
      ObjectTable.find_or_add(found_in(s, names()).of_part, part, no_facts)
    )
  };
};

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

let closure = (part, env): closure => {
  part,
  env,
  found: None,
  needed: None,
  key: None,
  typ: None,
};

/* Where [facts] has the part with [env]. None for what is made anew each time. */
let place_of_env = (facts, env: env): option(at_args) => {
  let next = (at, v) =>
    switch (v) {
    | Closure(c) => Some(ObjectTable.find_or_add(at.closures, c, no_args))
    | Unknown_type(x) =>
      switch (List.Assoc.find(at.unknowns, x, ~equal=equal_unknown)) {
      | Some(at) => Some(at)
      | None =>
        let new_ = no_args();
        at.unknowns = [(x, new_), ...at.unknowns];
        Some(new_);
      }
    | Made(_) => None
    };
  List.fold(env, ~init=Some(facts.at_args), ~f=(at, frame) =>
    switch (frame) {
    | Args(args) =>
      Array.fold(args, ~init=at, ~f=(at, v) =>
        Option.bind(at, ~f=next(_, v))
      )
    | Self(_) => None
    }
  );
};

/* [part] with [env] for the names in it, or what it only names. The same at the
   same arguments is one object, so `type G(a) = (F(a), F(a))` has what F(a) is
   once, however long the chain of such types. */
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
      let v = Closure(closure(part, []));
      facts.closed = Some(v);
      v;
    };
  | (_, [_, ..._]) =>
    let make = () => Closure(closure(part, env));
    switch (place_of_env(facts(s, part), env)) {
    | Some({ made: Some(v), _ }) => v
    | Some(at) =>
      let v = make();
      at.made = Some(v);
      v;
    | None => make()
    };
  };

let of_typ = (s, ty: Typ.t) => value(s, Part.of_typ(ty), []);
let result_at = (s, body, argument) =>
  switch (body) {
  | Independent(v) => v
  | At_argument(part, env) => value(s, part, [Self(argument), ...env])
  };

/* The path of a result can mention the arguments of enclosing
   functions and, when selected, the module it belongs to. */
let known_in = (~this=?, parameters) => {
  let part =
    Part.of_known(
      ~parameters=List.map(parameters, ~f=fst),
      ~relative=Option.is_some(this),
    );
  let env =
    List.fold_right(
      parameters,
      ~init=Option.value_map(this, ~default=[], ~f=p => [Self(p)]),
      ~f=((_, p), rest) =>
      [Self(p), ...rest]
    );
  ty => (part(ty), env);
};

let result_member = (s, x, arg) => {
  let read = known_in([(x, arg)]);
  ty => {
    let (p, env) = read(ty);
    value(s, p, env);
  };
};

let at_root = (~in_scope=true, root, typ) => {
  root,
  steps: [],
  typ,
  about: Known.nothing,
  parameters: [],
  base: None,
  in_scope,
  has_vectors:
    switch (root) {
    | Ended({ thing, _ }) => Thing.is_vector(thing)
    | Tuple(es) => List.exists(es, ~f=e => TupleEntry.value(e).has_vectors)
    | Module(_)
    | The(_)
    | Literal(_)
    | Unfinished(_)
    | Nobody => false
    },
  called: Itself(root),
  known_as: None,
  needed_by: None,
  open_: None,
  speaks_of_vectors: None,
  path_key: None,
};
/* Number parameters from this part, including those its siblings refer to. */
let around = (s, part: Part.t, ~self): env => {
  let rec go = (up, binders: list(Part.binder)): env =>
    switch (binders) {
    | [] => []
    | [Params(xs), ...rest] => [
        Args(
          Array.init(List.length(xs), ~f=i => Unknown_type(Around(up, i))),
        ),
        ...go(up + 1, rest),
      ]
    | [Members(signature), ...rest] =>
      let rest = go(up + 1, rest);
      let typ = lazy(Some(value(s, Lazy.force(signature), rest)));
      [Self(self(up, typ)), ...rest];
    };
  go(0, part.around);
};

/* A part with nothing known of the names in it. */
let symbolic = (s, part: Part.t): value => {
  let facts = facts(s, part);
  switch (facts.symbolic) {
  | Some(v) => v
  | None =>
    let self = (up, typ) => at_root(The(Self_around(up)), typ);
    let v = Closure(closure(part, around(s, part, ~self)));
    facts.symbolic = Some(v);
    v;
  };
};

/* [about]: what is known of what is there. */
let step_into = (p: path, step, ~about, typ) => {
  root: p.root,
  steps: [step, ...p.steps],
  typ,
  about,
  parameters:
    switch (step, Known.parameter(p.about)) {
    | (Argument(q, _), Some(x)) => [(x, q), ...p.parameters]
    | (Argument(_), None)
    | (Field(_) | Types(_), _) => p.parameters
    },
  base:
    switch (step) {
    | Field(_) => Some(Option.value(p.base, ~default=p))
    | Argument(_)
    | Types(_) => None
    },
  called:
    switch (step) {
    | Field(name) => Field_of(p.called, name)
    | Argument(q, _) => Call_of(p.called, q.called)
    | Types(args) => Types_of(p.called, args)
    },
  in_scope:
    p.in_scope
    && (
      switch (step) {
      | Argument(q, _) => q.in_scope
      | Field(_)
      | Types(_) => true
      }
    ),
  has_vectors:
    p.has_vectors
    || (
      switch (step) {
      | Argument(q, _) => q.has_vectors
      | Field(_)
      | Types(_) => false
      }
    ),
  known_as: None,
  needed_by: None,
  open_: None,
  speaks_of_vectors: None,
  path_key: None,
};

/* Whether [v] was put in from outside, by a name that [env] has. */
let is_argument = (env: env, v) =>
  List.exists(
    env,
    ~f=
      fun
      | Args(args) => Array.exists(args, ~f=phys_equal(v))
      | Self(_) => false,
  );

/* A definition of its head is another part, or an argument, which the caller
   can have still to look at. */
type outcome =
  | Done(seen)
  | Is(value);

let made = head => {
  head,
  at: Made(head),
  calls: [],
  stuck: None,
};
/* An error on the way, or a hole. */
let nothing = Done(made(unknown));

/* What there is to say where [part] is needed for its own head. Each definition on
   the way around that was come to by its name is not contractive. If it goes
   through what an `..l` is of, as in `type A = A..x`, the error is there: it has
   no such entry. */
let not_contractive = (part: Part.t): need_of_itself => {
  let around =
    List.take_while(
      search.on_the_way,
      ~f=
        fun
        | Head(p) => !phys_equal(p, part)
        | Called(_)
        | Operand => true,
    );
  let bodies =
    List.filter_map(
      around,
      ~f=
        fun
        | Called({ body, _ }) => Some(Lazy.force(body))
        | Head(_)
        | Operand => None,
    );
  let circle = [
    part,
    ...List.filter_map(
         around,
         ~f=
           fun
           | Head(p) when p.busy => Some(p)
           | Head(_)
           | Called(_)
           | Operand => None,
       ),
  ];
  let has_operand =
    List.exists(
      around,
      ~f=
        fun
        | Operand => true
        | Head(_)
        | Called(_) => false,
    );
  let is_in_circle = body => List.exists(circle, ~f=phys_equal(body));
  if (!has_operand) {
    {
      only_itself: bodies,
      circle,
    };
  } else if (List.exists(bodies, ~f=is_in_circle)) {
    {
      /* A definition that asks for its own entries, as `type A = Id(A)..x` too: the
         error is at that A (Mark.TypWantProduct). */

      only_itself: [],
      circle: [],
    };
  } else {
    {
      only_itself: [],
      circle,
    };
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

/* VALID for the life of the written extension. In two tuple literals
   the labels and open slots do not depend on the arguments. Keep just
   the parts, never the values that their parameters stand for. */
let literal_extensions: ObjectTable.t(Part.t, option(Part.tuple(Part.t))) =
  ObjectTable.create();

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
let rec look = (s, v: value): seen =>
  switch (v) {
  | Made(head) => made(head)
  | Unknown_type(x) => {
      head: Variable(Unknown_var(x)),
      at: v,
      calls: [],
      stuck: None,
    }
  | Closure({ found: Some(seen), _ }) => seen
  | Closure(c) =>
    switch (find(s, c)) {
    | Done(seen) => seen
    | Is(v) => keep(c, after(c, look(s, v)))
    }
  }
/* What was found of [c] is kept. */
and keep = (c, seen) => {
  c.found = Some(seen);
  seen;
}
and head_of = (s, v) => look(s, v).head
/* What was found of [c], on the way of which [seen] was. */
and after = (c, seen) => {
  ...seen,
  calls: [c, ...seen.calls],
}
/* What is said of a part that is still looked for, for whoever needs it on its own
   way, is no answer about it, and is not kept: it lacks the way. */
and find = (s, { part, _ } as c: closure): outcome =>
  if (part.busy) {
    Done({
      ...made(unknown),
      stuck: Some(Needs_itself(not_contractive(part))),
    });
  } else {
    part.busy = true;
    let outcome =
      Exn.protect(
        ~f=() => through(Head(part), () => reduce(s, c)),
        ~finally=() => part.busy = false,
      );
    switch (outcome) {
    | Done(seen) => Done(keep(c, seen))
    | Is(_) => outcome
    };
  }
/* What [v] is, found inside of the part that it was put in, or, if it is put
   in from outside, for whoever asked for that part. */
and inside = (s, env: env, v: value): outcome =>
  if (is_argument(env, v)) {
    Is(v);
  } else {
    switch (v) {
    | Closure({ found: None, _ } as c) =>
      switch (find(s, c)) {
      | Done(_) as found => found
      | Is(v) => inside(s, env, v)
      }
    | Closure({ found: Some(_), _ })
    | Unknown_type(_)
    | Made(_) => Done(look(s, v))
    };
  }
/* The head of a definition's body, whose arguments may come from [env]. */
and body_head = (s, env: env, part: Part.t, own): outcome =>
  switch (part.form, value(s, part, own)) {
  | (Param(_), v) => inside(s, env, v)
  | (_, Closure({ found: None, _ } as c)) =>
    switch (find(s, c)) {
    | Done(_) as found => found
    | Is(v) => inside(s, env, v)
    }
  | (_, v) => Done(look(s, v))
  }
/* The kind of a head that is no [Abs]: its own is found from its body ([kind]). */
and kind_of_head = (s, head): TypKind.t =>
  switch (head) {
  | Variable(Named(x)) =>
    Option.value(
      Ctx.lookup_tvar_typ_kind(s.ctx, x),
      ~default=TypKind.Unknown,
    )
  | Hidden(p, name) =>
    switch (
      Option.bind(signature_at(s, p), ~f=((signature, _)) =>
        Part.type_member(signature, name)
      )
    ) {
    | Some(Abstract(n)) => TypKind.of_param_count(n)
    /* A signature that is not in the type (Outside), or that lacks it. */
    | Some(Value(_) | Manifest(_))
    | None => Unknown
    }
  | Applied(fn, _) =>
    switch (kind_of_head(s, fn)) {
    | Arrow(_, result) => result
    | Unknown
    /* Only what takes types is applied. */
    | Type => Unknown
    }
  | Unknown(_)
  | Abs(_) => Unknown
  /* A parameter has kind `*`, and no other form is a type function. */
  | Variable(Unknown_var(_))
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | List(_)
  | Arrow(_)
  | Prod(_)
  | Sum(_)
  | Poly(_)
  | Sig(_) => Type
  }
/* How many types it takes, by its kind; None if that is not known. */
and arity = (s, head): option(int) =>
  switch (kind_of_head(s, head)) {
  | Arrow(params, _) => Some(List.length(params))
  | Type => Some(0)
  | Unknown => None
  }
and reduce = (s, { part, env, _ } as c: closure): outcome => {
  let here = part => value(s, part, env);
  let whole = part => look(s, here(part));
  /* It is a head as it is. */
  let is = head =>
    Done({
      head,
      at: Closure(c),
      calls: [],
      stuck: None,
    });
  /* What it is reduced to. */
  let then_ = outcome =>
    switch (outcome) {
    | Done(seen) => Done(after(c, seen))
    | Is(_) => outcome
    };
  let give = head => then_(Done(made(head)));
  let nothing = then_(nothing);
  /* So is what is made of one that needs its own head. */
  let nothing_of = (parts: list(seen)) =>
    then_(
      Done({
        ...made(unknown),
        stuck: List.find_map(parts, ~f=({ stuck, _ }) => stuck),
      }),
    );
  /* An operand of `..l` or an extension may not reduce to a type variable (§1).
     That is an error where it is written (Mark.TypWantProduct),
     and it is `?` there, at whatever arguments. What is written
     leads through no part that it does not lead through at arguments. */
  let operand = (part: Part.t) =>
    through(Operand, () =>
      is_variable(head_of(s, symbolic(s, part)))
        ? made(unknown) : whole(part)
    );
  switch (part.form) {
  | Unknown(p) => is(Unknown(p))
  | Atom(c) => is(Atom(c))
  | DrvQuoteTy(q) => is(DrvQuoteTy(q))
  | Label(l) => is(Label(l))
  | List(ty) => is(List(here(ty)))
  | Arrow(a, binder, b) =>
    let result =
      switch (binder) {
      | None => Independent(here(b))
      | Some(_) => At_argument(b, env)
      };
    is(Arrow(here(a), result));
  | Prod(entries) => is(Prod(Part.map_tuple(entries, ~f=here)))
  | Sum(ctrs) => is(Sum(ConstructorMap.map_preserving(here, ctrs)))
  | Abs(n, body) => is(Abs(n, body, env))
  | Poly(n, body) => is(Poly(n, body, env))
  | Sig(signature) => is(Sig(signature, env))
  | Param(_) => Is(here(part))
  | Name(x) =>
    switch (Ctx.lookup_tvar(s.ctx, x)) {
    | Some(Singleton(ty)) => then_(body_head(s, env, Part.of_typ(ty), []))
    | Some(Abstract | Called(_)) => is(Variable(Named(x)))
    /* It is not in scope: an error where it is written (Mark.TypFreeTypeVariable).
       A program that runs has no aliases, and its casts to them do nothing. */
    | None => nothing
    }
  | Rec(d) => then_(body_head(s, env, Lazy.force(d.body), env))
  | Again(up, d) =>
    search.on_the_way = [Called(d), ...search.on_the_way];
    then_(body_head(s, env, Lazy.force(d.body), List.drop(env, up)));
  | Own(up, name) =>
    switch (List.nth(env, up)) {
    | Some(Self(p)) =>
      switch (signature_at(s, p)) {
      /* It was left out of the signature that still names it (Part.form). */
      | Some((signature, _))
          when Option.is_none(Part.type_member(signature, name)) =>
        is(Hidden(p, name))
      | Some(_)
      | None => member(s, c, p, name)
      }
    | Some(Args(_))
    | None => Part.impossible("a member without its signature")
    }
  /* What its signature says is not known. */
  | Outside(up, TypeRoot(name) | ValueRoot(name)) =>
    is(Hidden(at_root(The(Self_outside(up)), lazy(None)), name))
  | Apply(fn, args) =>
    let fn = whole(fn);
    let args = List.map(args, ~f=here);
    switch (apply(fn.head, args)) {
    | Some((part, own)) => then_(body_head(s, env, part, own))
    | None
        when
          is_variable(fn.head)
          && Option.for_all(arity(s, fn.head), ~f=n =>
               n == List.length(args)
             ) =>
      let head = Applied(fn.head, args);
      List.is_empty(fn.calls) ? is(head) : give(head);
    /* No type function, or one that takes another number of types: an error
       at the application (Mark.TypParamApplyNonArrowKind). Of an unknown one
       nothing is known, and that is no error. */
    | None =>
      switch (fn.head) {
      | Unknown(_) => nothing_of([fn])
      /* Any other head is known, and does not take these. */
      | _ =>
        nothing_of([
          {
            ...fn,
            stuck: Some(Misapplied),
          },
        ])
      }
    };
  | Project(e, name) =>
    let e = operand(e);
    let is_value =
      switch (e.head, name) {
      | (Sig(signature, _), Some(name)) =>
        Option.is_none(Part.type_member(signature, name))
      | _ => false
      };
    switch (Option.bind(name, ~f=entry(s, e))) {
    | Some(v) when is_value =>
      switch (inside(s, env, v)) {
      | (Done({ head: Sig(_), _ }) | Is(_)) as found => then_(found)
      /* A parameter can be the type of a module. */
      | Done({ head, _ }) as found when is_variable(head) => then_(found)
      /* It can be a module, or needs itself: then the error is there. */
      | Done({ head: Unknown(_), _ }) as found => then_(found)
      /* A value of any other type is no module: an error at the name
         (Mark.ModuleTypeMemberNotFound). */
      | Done(_) => nothing
      }
    | Some(v) => then_(inside(s, env, v))
    /* The name is a hole, or an error: it has no such entry
       (Mark.TypDotOnType). */
    | None => nothing_of([e])
    };
  | Extend(a, b) =>
    let (left, right) = (operand(a), operand(b));
    switch (left.head, right.head) {
    | (Prod(l), Prod(r)) =>
      let product =
        switch (a.form, b.form) {
        | (Prod(l), Prod(r)) =>
          /* As for Prod, taking one field need not instantiate its siblings.
             A(t) can ask for a different one at every A([t]). */
          ObjectTable.find_or_add(literal_extensions, part, () =>
            extension(l, r)
          )
          |> Option.map(~f=Part.map_tuple(~f=here))
        /* The labels themselves may have come from other definitions. */
        | _ => extension(l, r)
        };
      switch (product) {
      | Some(tuple) => give(Prod(tuple))
      /* A label that is a hole could be one of the other's. */
      | None => nothing
      };
    /* Only tuples extend each other: an error where it is written
       (Mark.TypWantProduct). */
    | _ => nothing_of([left, right])
    };
  | Member(p, name) => member(s, c, path(s, p, env), name)
  | Type_of(p) =>
    switch (Lazy.force(path(s, p, env).typ)) {
    | Some(v) => then_(inside(s, env, v))
    /* The value is not in scope, or it is applied and is no function. The
       error is where it is written. */
    | None => nothing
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
and entry = (s, e: seen, name): option(value) =>
  switch (e.head) {
  | Prod({ named, is_open, _ }) =>
    switch (named(name)) {
    | Some(v) => Some(v)
    | None => Lazy.force(is_open) ? Some(Made(unknown)) : None
    }
  | Sig(signature, env) =>
    let nobody = at_root(Nobody, lazy(Some(e.at)));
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
and extension
    : 'a. (Part.tuple('a), Part.tuple('a)) => option(Part.tuple('a)) =
    (left, right) => {
  let (left, right) = (
    Lazy.force(left.entries),
    Lazy.force(right.entries),
  );
  let entries = List.map(~f=({ value, _ }: Part.entry('a)) => value);
  let is_open_entry = entry =>
    List.exists(left @ right, ~f=(e: Part.entry('a)) =>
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
      Part.tuple(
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
      ),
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
and member = (s, { env, _ } as c: closure, p: path, name): outcome => {
  let then_ =
    fun
    | Done(seen) => Done(after(c, seen))
    | Is(_) as from_outside => from_outside;
  let abstract =
    Done({
      head: Hidden(p, name),
      at: Closure(c),
      calls: [],
      stuck: None,
    });
  let nothing = then_(nothing);
  switch (signature_at(s, p)) {
  | Some((signature, own)) =>
    switch (Part.type_member(signature, name)) {
    | Some(Manifest({ body, _ })) =>
      then_(body_head(s, env, Lazy.force(body), own))
    | Some(Abstract(_)) =>
      switch (p) {
      | { root: Nobody, steps: [], _ } => nothing
      /* A type that names a module out of its scope is an error where that
         ends (Mark.HiddenType). */
      | _ => p.in_scope ? abstract : nothing
      }
    /* `M.T` says that M has no type T (Mark.ModuleTypeMemberNotFound). */
    | Some(Value(_))
    | None => nothing
    }
  | None =>
    switch (p.root, type_at(s, p)) {
    /* A signature that is not in the type (Outside). */
    | (The(_), None) => abstract
    /* It is no module, or not in scope: an error where it is written
       (Mark.TypWantModule). */
    | (_, Some(_) | None) => nothing
    }
  };
}
/* In argument position a product is a tree of paths. It has no selections
   or steps of its own. A label still to be filled makes the call open. */
and tuple_argument = (entries: list(TupleEntry.t(path))) =>
  if (List.exists(entries, ~f=TupleEntry.label_unknown)) {
    at_root(Unfinished(Internal), lazy(None));
  } else {
    let in_scope =
      List.for_all(entries, ~f=e => TupleEntry.value(e).in_scope);
    at_root(~in_scope, Tuple(entries), lazy(None));
  }
/* Only a tuple with known entries supplies their paths here. Compare
   asks about projections when it meets a written tuple and a name. */
and as_argument = (s, ~expand, p: path, parts) =>
  switch (type_at(s, p)) {
  | Some(Prod({ entries, _ })) =>
    let leaf = x => Option.map(path_of_known(s, ~this=p, x), ~f=expand);
    let project = name => field(s, p, name);
    switch (
      arguments(s, ~leaf, ~tuple=tuple_argument, ~project, entries, parts)
    ) {
    | Some(tuple) => {
        ...tuple,
        /* A named tuple already has an order, even at an unknown input. */
        typ: p.typ,
        called: p.called,
      }
    | None => p
    };
  | _ => p
  }
and arguments
    :
        'a.
        (
          scope,
          ~leaf: Typ.t => option('a),
          ~tuple: list(TupleEntry.t('a)) => 'a,
          ~project: string => 'a=?,
          Lazy.t(list(Part.entry(value))),
          list(Known.t)
        ) =>
        option('a)
       =
    (s, ~leaf, ~tuple, ~project=?, entries, parts) => {
  let entries =
    List.map(Lazy.force(entries), ~f=({ value, _ }: Part.entry(value)) =>
      value
    );
  let entry = (e, part: Known.t) => {
    let found =
      switch (part.at, part.parts) {
      | (Some(x), _) => leaf(x)
      | (None, Entries(parts)) =>
        switch (head_of(s, TupleEntry.value(e))) {
        | Prod({ entries, _ }) => arguments(s, ~leaf, ~tuple, entries, parts)
        | _ => None
        }
      | _ => None
      };
    switch (found, project) {
    | (None, Some(f)) => Option.map(TupleEntry.known_label_name(e), ~f)
    | _ => found
    };
  };
  switch (List.map2(entries, parts, ~f=entry)) {
  | Ok(xs) =>
    Option.map(Option.all(xs), ~f=xs =>
      tuple(TupleEntry.with_values(entries, xs))
    )
  | Unequal_lengths => None
  };
}
/* A path by its first name. One object of it is read once. */
and path = (~argument_position=false, s, p: Part.path, env: env): path => {
  let known = typ => lazy(Some(typ));
  let part = part => value(s, part, env);
  let seen = lazy(ObjectTable.create());
  let named = lazy(ObjectTable.create());
  /* Distinct written arguments can lead to the same named tuple. */
  let rec expand = (p: path) =>
    switch (p.about.parts) {
    | Entries(parts) =>
      ObjectTable.find_or_add(Lazy.force(named), p, () =>
        as_argument(s, ~expand, p, parts)
      )
    | _ => p
    }
  and argument = p =>
    ObjectTable.find_or_add(Lazy.force(seen), p, () => expand(read(p)))
  and read = (p: Part.path) =>
    switch (p) {
    | Root(x) => module_named(s, x)
    | Ended(entry) => ended(s, entry)
    | This(up) =>
      switch (Option.bind(up, ~f=List.nth(env))) {
      | Some(Self(p)) => p
      | Some(Args(_)) => Part.impossible("a thing that is no module")
      | None => at_root(Nobody, lazy(None))
      }
    | Literal(a) => at_root(Literal(a), lazy(None))
    | Unfinished(p) => at_root(Unfinished(p), known(Made(Unknown(p))))
    | Sibling(up, name) =>
      switch (List.nth(env, up)) {
      | Some(Self(p)) => field(s, p, name)
      | Some(Args(_))
      | None => Part.impossible("a module without its signature")
      }
    | Beyond(up, name) =>
      field(s, at_root(The(Self_outside(up)), lazy(None)), name)
    | Select(p, name) => field(s, read(p), name)
    | Narrow(p, signature) =>
      let p = read(p);
      let signature = part(signature);
      {
        ...p,
        typ: known(signature),
        called: View_of(p.called, signature),
      };
    | Tuple(es) => tuple_argument(List.map(es, ~f=TupleEntry.map(argument)))
    | Call(f, x) => apply_path(s, read(f), argument(x))
    | Instantiate(p, args) =>
      let p = read(p);
      let args = List.map(args, ~f=part);
      let typ =
        lazy(
          switch (type_at(s, p)) {
          | Some(Poly(Some(n), body, env)) when n == List.length(args) =>
            Some(value(s, body, [Args(Array.of_list(args)), ...env]))
          | Some(Unknown(_) as head) => Some(Made(head))
          | Some(_)
          | None => None
          }
        );
      step_into(p, Types(args), ~about=Known.result_of(p.about), typ)
      |> by_first_name(s, typ);
    };
  argument_position ? argument(p) : read(p);
}
and apply_path = (s, f, arg) => {
  let head = lazy(type_at(s, f));
  /* A hole in an argument still leaves the function's input. */
  let input =
    lazy(
      switch (Lazy.force(head)) {
      | Some(Arrow(input, _)) => Some(input)
      | _ => None
      }
    );
  let typ =
    lazy(
      switch (Lazy.force(head)) {
      | Some(Arrow(_, result)) => Some(result_at(s, result, arg))
      | Some(Unknown(_) as head) => Some(Made(head))
      | Some(_)
      | None => None
      }
    );
  step_into(f, Argument(arg, input), ~about=Known.result_of(f.about), typ)
  |> by_first_name(s, typ);
}
/* The module [x], or the one that it is a second name of. */
and module_named = (s, x) =>
  switch (Ctx.lookup_var_named(s.ctx, x)) {
  | None => at_root(~in_scope=false, Module(x), lazy(None))
  | Some({ typ, known, _ }) =>
    let found = found_in(s, [x]);
    switch (found.module_) {
    | Some(p) => p
    | None =>
      let p = named(s, Module(x), typ, known);
      found.module_ = Some(p);
      p;
    };
  }
/* The same for one whose name has ended: its entry says what it is. */
and ended = (s, { typ, known, _ } as entry: Grammar.hidden(_)) => {
  let names = TypWalk.free_vars_of_ended(entry);
  ObjectTable.find_or_add(found_in(s, names).of_ended, entry, () =>
    named(s, Ended(entry), typ, known)
  );
}
and named = (s, root, typ, known) =>
  {
    ...at_root(root, lazy(None)),
    about: known,
  }
  |> by_first_name(s, lazy(Some(of_typ(s, typ))))
/* [p], or the path that it is a second name of. What is known of its parts by
   both names is the same. */
and by_first_name = (s, typ, p: path): path => {
  let this = Option.value(p.base, ~default=p);
  switch (Option.bind(p.about.at, ~f=path_of_known(s, ~this))) {
  | None => {
      ...p,
      typ,
    }
  | Some(first) =>
    let (about, base, parameters) =
      switch (p.about.parts) {
      | Nothing => (first.about, first.base, first.parameters)
      | Entries(_)
      | Members(_)
      | Result(_)
      | Elements(_) => (
          {
            ...p.about,
            at: None,
          },
          p.base,
          p.parameters,
        )
      };
    {
      ...first,
      typ,
      about,
      base,
      parameters,
      called: p.called,
      /* A spelling in a result can name the formal argument. Only the
         first path was read with its arguments in place. */
      known_as:
        List.is_empty(this.parameters)
          ? Option.first_some(first.known_as, p.about.at) : first.known_as,
    };
  };
}
and path_of_known = (s, ~this, ty) => {
  let (part, env) = known_in(~this, this.parameters, ty);
  path_of_part(s, part, env);
}
and path_of_part = (s, part, env) =>
  switch (part) {
  | { form: Unknown(p), _ } => Some(path(s, Unfinished(p), env))
  /* A context has a path as a type. */
  | { form: Type_of(p), _ } => Some(path(s, p, env))
  | { form: Name(x), _ } => Some(module_named(s, x))
  | _ => None
  }
/* A member of a module, or an entry of a tuple by its label. */
and field = (s, p: path, name) =>
  switch (p.root, p.steps) {
  | (Tuple(entries), []) =>
    let entries = TupleEntry.without_repeated_labels(entries);
    switch (LabeledTuple.find_label(TupleEntry.get_label, entries, name)) {
    | Some(entry) => TupleEntry.value(entry)
    | None => selected(s, p, name)
    };
  /* Only a bare tuple root has entries to project directly; every other root or stepped path projects through its type. */
  | _ => selected(s, p, name)
  }
and selected = (s, p: path, name) => {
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
        | Some(Prod({ named, _ })) =>
          Some(Option.value(named(name), ~default=Made(unknown)))
        | Some(_)
        | None => None
        }
      }
    );
  step_into(p, Field(name), ~about=known_of_field(s, p, name), typ)
  |> by_first_name(s, typ);
}
/* What is known of the entries of a tuple has them by their places, which its type says. */
and known_of_field = (s, p: path, name) =>
  switch (p.about.parts) {
  | Entries(_) =>
    switch (type_at(s, p)) {
    | Some(Prod({ entries, is_open, _ })) =>
      let place =
        List.findi(
          Lazy.force(entries), ~f=(_, { value, _ }: Part.entry(value)) =>
          Option.exists(
            TupleEntry.known_label_name(value),
            ~f=String.equal(name),
          )
        );
      switch (place) {
      | Some((i, _)) => Known.entry(p.about, i)
      /* A label hole can still name one of the known entries. */
      | None => Lazy.force(is_open) ? Known.hole : Known.nothing
      };
    /* Only a product assigns positions to the known entries. */
    | Some(_)
    | None => Known.nothing
    }
  | Members(_)
  | Result(_)
  | Elements(_)
  | Nothing => Known.member(p.about, name)
  };

let argument = (ctx, ty, k: Known.t) =>
  switch (k.at, k.parts) {
  | (None, Entries(parts)) =>
    let s = scope(ctx);
    switch (head_of(s, of_typ(s, ty))) {
    | Prod({ entries, _ }) =>
      arguments(
        s,
        ~leaf=Option.some,
        ~tuple=
          es =>
            {
              term: Grammar.Prod(es),
              annotation: IdTagged.IdTag.temp(),
            },
        entries,
        parts,
      )
    | _ => None
    };
  | _ => k.at
  };

let path_of_typ = (s, ty) => path_of_part(s, Part.of_typ(ty), []);
let argument_path = (s, ty) =>
  Option.map(Part.argument(ty), ~f=p =>
    path(~argument_position=true, s, p, [])
  );

let at_known = (s, root, known, typ) => {
  let typ = lazy(Some(typ));
  {
    ...at_root(root, typ),
    about: known,
  }
  |> by_first_name(s, typ);
};

let equal_needed = (a, b) =>
  switch (a, b) {
  | (An_unknown(a), An_unknown(b)) => equal_unknown(a, b)
  | (A_name(a), A_name(b)) => TyVar.equal(a, b)
  | (Of_nobody, Of_nobody) => true
  | (An_unknown(_), A_name(_) | Of_nobody)
  | (A_name(_), An_unknown(_) | Of_nobody)
  | (Of_nobody, An_unknown(_) | A_name(_)) => false
  };
let equal_key = (a: key, b: key) =>
  a.id == b.id && List.equal(equal_needed, a.vars, b.vars);
let add = (needs, need) =>
  switch (
    List.find(needs, ~f=({ what, _ }) => equal_needed(what, need.what))
  ) {
  | None => [need, ...needs]
  | Some(old) when (old.exact || !need.exact) && (old.given || !need.given) => needs
  | Some(old) => [
      {
        ...old.exact || !need.exact ? old : need,
        given: old.given || need.given,
      },
      ...List.filter(needs, ~f=n => !phys_equal(n, old)),
    ]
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
let given =
  List.map(~f=need =>
    {
      ...need,
      given: true,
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
  let is_called =
    List.exists(
      steps,
      ~f=
        fun
        | Argument(_) => true
        | Field(_)
        | Types(_) => false,
    );
  let rooted = what => (
    "x",
    [
      Variable_of({
        what,
        exact: true,
        given: is_called,
        member: None,
      }),
    ],
  );
  let (text, parts) =
    switch (root) {
    | Module(x)
    | Ended({ name: x, _ }) => rooted(A_name(x))
    | The(x) => rooted(An_unknown(x))
    | Literal(a) => ("l" ++ quoted(Atom.key(a)), [])
    | Tuple(es) =>
      let label = e =>
        Option.value_map(
          TupleEntry.known_label_name(e),
          ~default="-",
          ~f=quoted,
        );
      (
        "(" ++ String.concat(List.map(es, ~f=label)) ++ ")",
        List.map(es, ~f=e => An_argument(TupleEntry.value(e))),
      );
    | Unfinished(_) => ("?", [])
    | Nobody => ("n", [])
    };
  let of_step = step =>
    switch (step) {
    | Field(name) => ("." ++ quoted(name), [])
    | Argument(p, _) => ("()", [An_argument(p)])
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
let rec parts_of = (~casts, head: head): (string, list(child)) =>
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
          given: false,
          member: None,
        }),
      ],
    )
  | List(v) => ("[]", [Value(v)])
  | Arrow(a, b) =>
    let result =
      switch (b) {
      | Independent(v) => Value(v)
      | At_argument(body, env) => Under(body, env)
      };
    ("->", [Value(a), result]);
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
        | UnknownLabel => casts ? "=" ++ quoted(Label.show(l)) : "="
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
  | Sig({ members, named_members: _, holes, open_items }, env) =>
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
      @ (casts ? List.map(open_items, ~f=of_item) : []);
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
    let (text, parts) = parts_of(~casts, fn);
    (
      "(" ++ text ++ ")" ++ Int.to_string(List.length(args)),
      parts @ List.map(args, ~f=v => Value(v)),
    );
  };

/* What says yes to a question 'q in the head of a type: something of its own, or
   a part of it if that does, a member of a signature with its name. */
type says('q, 'found) =
  | Here('found)
  | In(option(string), 'q, value);
/* How far down the nearest thing is that says yes: in the part itself, and by way of
   each type that a name around it stands for, given by how many binders further out
   it is and its place there. */
type distances('q) = {
  own: option(int),
  through: list((('q, int, int), int)),
};

/* RULE (the page, §7). Whether a type says yes to a question, and where the nearest
   part is that does, by the names of the members it is under. The least set over
   the parts, found in rounds as [needs] is: a parameter says what its argument
   does, so `F([a])`, which grows without end, is asked nothing new. The rounds end,
   as there are finitely many parts and a distance only gets less. What a part leads
   to is found before a round, which goes from the last found to the first, so that a
   chain of definitions takes one. */
let nearest_that_says =
    (
      type q,
      ~look,
      ~is_open: path => bool,
      s,
      ~says: (q, seen) => list(says(q, 'found)),
      q: q,
      v: value,
    )
    : option((list(string), 'found)) => {
  /* An answer is for a part under any modules of these places. All else that a type
     of a module depends on is its signature, and that is read with the types around
     it as parameters ([around] in [of_part]). */
  let places =
    List.map(
      ~f=
        fun
        | Args(_) => `Types
        | Self({ root: Nobody, _ }) => `Nobody
        | Self({ root: The(_), _ }) => `Of_the_type
        | Self({ root: Unfinished(_), _ }) => `A_hole
        | Self(
            {
              root: Module(_) | Ended(_) | Literal(_) | Tuple(_),
              in_scope,
              _,
            } as p,
          ) =>
          `Module((in_scope, is_open(p))),
    );
  let min = Option.merge(~f=Int.min);
  let further = (n, { own, through }) => {
    own: Option.map(own, ~f=d => d + n),
    through: List.map(through, ~f=((x, d)) => (x, d + n)),
  };
  let none = {
    own: None,
    through: [],
  };
  /* What the first has stays in its place, so that [settle] sees when nothing is
     new. */
  let nearest: list(distances(q)) => distances(q) =
    List.fold(~init=none, ~f=(all, one) =>
      {
        own: min(all.own, one.own),
        through:
          List.fold(one.through, ~init=all.through, ~f=(all, (x, d)) =>
            List.Assoc.mem(all, x, ~equal=Poly.equal)
              ? List.map(all, ~f=((y, e)) =>
                  (y, Poly.equal(x, y) ? Int.min(d, e) : e)
                )
              : all @ [(x, d)]
          ),
      }
    );
  let found = Hashtbl.Poly.create();
  let asked = ref([]);
  /* Those that it is not known of yet what they lead to. */
  let new_ = ref([]);
  let changed = ref(false);
  /* VALID for one round: an argument can be one object in many places. */
  let of_closures = ref(ObjectTable.create());
  let argument = (env, up, i) =>
    switch (List.nth(env, up)) {
    | Some(Args(args)) => args[i]
    | Some(Self(_))
    | None => Part.impossible("a parameter without its binder")
    };
  let of_part = (q, part: Part.t, env) =>
    Hashtbl.find_or_add(
      found,
      (q, part.id, places(env)),
      ~default=() => {
        /* A sibling can name a parameter. So the signature around must use the same
           numbering as the part itself, also that of a module with a name, or the
           answer is for its arguments alone. */
        let self = (up, typ) =>
          switch (List.nth_exn(env, up)) {
          | Self(p) => {
              ...p,
              typ,
            }
          | Args(_) => Part.impossible("a signature without its binder")
          };
        let env = around(s, part, ~self);
        let part = ((q, part.id, places(env)), q, value(s, part, env));
        asked := [part, ...asked^];
        new_ := [part, ...new_^];
        changed := true;
        none;
      },
    );
  let rec of_value = (q, v) =>
    switch (v) {
    | Unknown_type(Around(up, i)) => {
        own: None,
        through: [((q, up, i), 0)],
      }
    | Unknown_type(Self_around(_) | Self_outside(_) | New(_)) => none
    | Made(_) => of_seen(q, look(s, v))
    | Closure({ part, env, _ } as c) =>
      let before = () =>
        Option.value(ObjectTable.find(of_closures^, c), ~default=[]);
      switch (List.Assoc.find(before(), q, ~equal=Poly.equal)) {
      | Some(distances) => distances
      | None =>
        let { own, through } = of_part(q, part, env);
        let distances =
          nearest([
            {
              own,
              through: [],
            },
            ...List.map(through, ~f=(((q, up, i), d)) =>
                 further(d, of_value(q, argument(env, up, i)))
               ),
          ]);
        ObjectTable.set(of_closures^, c, [(q, distances), ...before()]);
        distances;
      };
    }
  and of_seen = (q, seen) =>
    switch (seen.at) {
    | Unknown_type(_) => of_value(q, seen.at)
    | Closure(_)
    | Made(_) =>
      says(q, seen)
      |> List.map(
           ~f=
             fun
             | Here(_) => {
                 own: Some(0),
                 through: [],
               }
             | In(_, q, v) => further(1, of_value(q, v)),
         )
      |> nearest
    };
  let rec find_parts = () =>
    switch (new_^) {
    | [] => of_closures := ObjectTable.create()
    | [(_, q, v), ...rest] =>
      new_ := rest;
      ignore(of_seen(q, look(s, v)): distances(q));
      find_parts();
    };
  let rec distance = (q, v): option(int) => {
    let { own, _ } = of_value(q, v);
    if (!List.is_empty(new_^)) {
      find_parts();
    };
    List.iter(
      asked^,
      ~f=((key, q, v)) => {
        let before = Hashtbl.find_exn(found, key);
        let after = nearest([before, of_seen(q, look(s, v))]);
        if (!Poly.equal(before, after)) {
          Hashtbl.set(found, ~key, ~data=after);
          changed := true;
        };
      },
    );
    if (changed^) {
      changed := false;
      of_closures := ObjectTable.create();
      distance(q, v);
    } else {
      /* What was found is final now, and nothing below is new. */
      asked := [];
      own;
    };
  };
  let rec go = (q, v, n) =>
    List.find_map(
      says(q, look(s, v)),
      ~f=
        fun
        | Here(it) => Option.some_if(n == 0, ([], it))
        | In(name, q, v) =>
          Option.equal(Int.equal, distance(q, v), Some(n - 1))
            ? go(q, v, n - 1)
              |> Option.map(~f=((names, it)) =>
                   (Option.to_list(name) @ names, it)
                 )
            : None,
    );
  Option.bind(distance(q, v), ~f=go(q, v));
};

let inside_of = (at, env) => [
  Self(at_root(The(New(0)), lazy(Some(at)))),
  ...env,
];
/* Read a body at fresh types or at a fresh path with the type
   recorded by the enclosing signature or arrow. */
let under = (s, body: Part.t, env) => {
  let env =
    switch (body.around) {
    | [Params(xs), ..._] => [
        Args(Array.init(List.length(xs), ~f=i => Unknown_type(New(i)))),
        ...env,
      ]
    | [Members(signature), ..._] =>
      inside_of(value(s, Lazy.force(signature), env), env)
    | [] => env
    };
  value(s, body, env);
};
/* The types that a path is made with, those of its arguments, too, and a `?` for each
   module in it that is a hole. An argument can be one object in many places, and is
   gone into once. */
let types_in_path = (p: path): list(value) => {
  let seen = ObjectTable.create();
  let rec go = p =>
    switch (ObjectTable.find(seen, p)) {
    | Some () => []
    | None =>
      ObjectTable.set(seen, p, ());
      let root =
        switch (p.root) {
        | Unfinished(provenance) => [Made(Unknown(provenance))]
        | Tuple(es) => List.concat_map(es, ~f=e => go(TupleEntry.value(e)))
        | Module(_)
        | Ended(_)
        | The(_)
        | Literal(_)
        | Nobody => []
        };
      root
      @ List.concat_map(
          p.steps,
          ~f=
            fun
            | Field(_) => []
            | Argument(p, _) => go(p)
            | Types(args) => args,
        );
    };
  go(p);
};

/* Whether a type with this head has a part that [is_here] holds of, in the tree
   that one gets by going on below each constructor. [in_paths]: and in the types
   that its paths are made with. */
let is_in_tree =
    (~look, ~is_open, ~in_paths, ~is_here: head => bool, s, v): bool => {
  let says = ((), { head, _ }: seen) =>
    if (is_here(head)) {
      [Here()];
    } else {
      let part = v => In(None, (), v);
      List.concat_map(
        snd(parts_of(~casts=s.casts, head)),
        ~f=
          fun
          | Value(v) => [part(v)]
          | Under(body, env) => [part(under(s, body, env))]
          | In_a_path(v) => in_paths ? [part(v)] : []
          | An_argument(p) =>
            in_paths ? List.map(types_in_path(p), ~f=part) : []
          | Variable_of(_)
          | In_a_hole(_) => [],
      );
    };
  Option.is_some(
    nearest_that_says(~look, ~is_open=is_open(s), s, ~says, (), v),
  );
};

let rec is_a_hole =
  fun
  | Unknown(_)
  | Hidden({ root: Unfinished(_), _ }, _)
  | Abs(None, _, _)
  | Poly(None, _, _) => true
  | Applied(fn, _) => is_a_hole(fn)
  | Sum(ctrs) => ConstructorMap.has_bad_entry(ctrs)
  | Sig({ holes, _ }, _) => holes.values || holes.types
  | Prod(tuple) =>
    List.exists(
      Lazy.force(tuple.entries), ~f=({ value, _ }: Part.entry(value)) =>
      switch (value) {
      | Labeled(_, label, _) =>
        Label.equal_status(Label.status(label), UnknownLabel)
      | Unlabeled(_) => false
      }
    )
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | Variable(_)
  | List(_)
  | Arrow(_)
  | Hidden(_)
  | Abs(Some(_), _, _)
  | Poly(Some(_), _, _) => false;
/* This [look] does not ask whether a path is open. */
let has_a_hole =
  is_in_tree(
    ~look,
    ~is_open=(_, _) => false,
    ~in_paths=true,
    ~is_here=is_a_hole,
  );
let path_has_a_hole = (s, p) =>
  List.exists(types_in_path(p), ~f=has_a_hole(s));

/* Whether [f], which holds of vectors only, holds of one that a path is made of, or its
   arguments, but for those that the types in it speak of. */
let is_made_of = (~f, p: path) => {
  let seen = ObjectTable.create();
  let rec go = p =>
    p.has_vectors
    && Option.is_none(ObjectTable.find(seen, p))
    && {
      ObjectTable.set(seen, p, ());
      (
        switch (p.root) {
        | Ended({ thing, _ }) => f(thing)
        | Tuple(es) => List.exists(es, ~f=e => go(TupleEntry.value(e)))
        | Unfinished(_)
        | Module(_)
        | The(_)
        | Literal(_)
        | Nobody => false
        }
      )
      || List.exists(
           p.steps,
           ~f=
             fun
             | Argument(p, _) => go(p)
             | Field(_)
             | Types(_) => false,
         );
    };
  go(p);
};
let is_of_a_gap =
  fun
  | Hidden(p, _) => is_made_of(~f=Thing.has_a_gap(~of_other=?None), p)
  | _ => false;
let path_speaks_of = (s, ~f, p) => {
  let speaks_of = f =>
    is_made_of(~f, p)
    || List.exists(
         types_in_path(p),
         ~f=
           is_in_tree(
             ~look,
             ~is_open=(_, _) => false,
             ~in_paths=true,
             ~is_here=
               fun
               | Hidden(p, _) => is_made_of(~f, p)
               /* What is below another head is gone into. */
               | _ => false,
             s,
           ),
       );
  let speaks_of_vectors =
    switch (p.speaks_of_vectors) {
    | Some(it) => it
    | None =>
      let it = speaks_of(Thing.is_vector);
      p.speaks_of_vectors = Some(it);
      it;
    };
  speaks_of_vectors && speaks_of(f);
};
let has_a_hole_or_gap =
  is_in_tree(
    ~look,
    ~is_open=(_, _) => false,
    ~in_paths=true,
    ~is_here=head => is_a_hole(head) || is_of_a_gap(head),
  );

/* RULE (the page on holes, §1). `σ@•`: which thing it is depends on a hole. A path is
   `•` if it starts at a hole, or a `?` is in the tree of a type that it is made with,
   in an argument, too: `•.m = •`, `P(•) = •`, `P@<?> = •`. No abstract type of it is
   one of a thing that is known, so `(Σ@•).T(τ̄) = ?`.

   What is in a tree is asked of the heads as [reduce] finds them, where `P@<D>.T` is
   still a type of P@<D>: such a type can be in the tree of D itself. There a `?` is
   in the tree of `P@<?>.T` as one is in what the path is made with, so the answer is
   the same. All others ask for a head by the [look] that is below. */
let is_open = (s, p) =>
  switch (p.open_) {
  | Some(is) => is
  | None =>
    let is = path_has_a_hole(s, p);
    p.open_ = Some(is);
    is;
  };
let rec is_of_open_path = (s, head) =>
  switch (head) {
  | Hidden(p, _) => is_open(s, p)
  | Applied(fn, _) => is_of_open_path(s, fn)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | Variable(_)
  | List(_)
  | Arrow(_)
  | Prod(_)
  | Sum(_)
  | Abs(_)
  | Poly(_)
  | Sig(_) => false
  };
let look = (s, v) => {
  let seen = look(s, v);
  is_of_open_path(s, seen.head)
    ? {
      ...seen,
      head: unknown,
      at: Made(unknown),
    }
    : seen;
};
let head_of = (s, v) => look(s, v).head;
let nearest_that_says = (s, ~says, q, v) =>
  nearest_that_says(~look, ~is_open=is_open(s), s, ~says, q, v);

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
      given: false,
      member: None,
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
          let needs = need.exact ? exactly(needs) : needs;
          need.given ? given(needs) : needs;
        | Some(Self(_))
        | None => [need]
        }
      | An_unknown(Self_around(up)) =>
        switch (List.nth(env, up)) {
        | Some(Self(p)) =>
          let needs = of_member(p, need.member);
          need.given ? given(needs) : needs;
        | Some(Args(_))
        | None => [need]
        }
      | An_unknown(New(_) | Self_outside(_))
      | A_name(_)
      | Of_nobody => [need]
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
        | A_name(_)
        | Of_nobody => Some(need)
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
        | An_argument(p) => given(of_path(p))
        | Variable_of(need) => [need]
        | Under(part, env) => under(part, env)
        | In_a_hole(part, env) => exactly(under(part, env)),
    )
    |> union
  and of_head = head =>
    switch (head) {
    | Hidden(p, name) => of_member(p, Some(name))
    | _ => of_parts(snd(parts_of(~casts=s.casts, head)))
    }
  /* What a member of the module at [p] needs. */
  and of_member = (p, member) => {
    let fields =
      List.map(
        p.steps,
        ~f=
          fun
          | Field(name) => Some(name)
          | Argument(_)
          | Types(_) => None,
      )
      |> Option.all;
    let member =
      switch (member, fields) {
      | (Some(name), Some(fields)) =>
        Some(String.concat(~sep=".", List.rev([name, ...fields])))
      | (_, _) => member
      };
    List.map(of_path(p), ~f=need =>
      {
        ...need,
        member: Option.first_some(need.member, member),
      }
    );
  }
  and of_path = p =>
    switch (p.needed_by) {
    | Some((pass, needs)) when pass == search.pass => needs
    | Some(_)
    | None =>
      let root =
        switch (p.root) {
        | Nobody => [
            {
              what: Of_nobody,
              exact: true,
              given: false,
              member: None,
            },
          ]
        | Module(_)
        | Ended(_)
        | The(_)
        | Literal(_)
        | Tuple(_)
        | Unfinished(_) => []
        };
      let needs = root @ of_parts(snd(parts_of_path(p)));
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
   end. It has no kind, and [on_endless] is told. [on_look]: is told each look. */
let at_new =
    (
      ~on_endless=() => (),
      ~on_look=(_: seen) => (),
      s,
      ~params=0,
      ~then_=[],
      v: value,
    )
    : (int, head) => {
  let rec go = (~opened=[], n, then_, { head, _ } as seen) => {
    on_look(seen);
    switch (then_) {
    | [name, ...then_] when n >= params =>
      switch (entry(s, seen, name)) {
      | Some(v) => go(~opened, n, then_, look(s, v))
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
          look(s, value(s, body, [Args(args), ...env])),
        );
      /* A hole for the parameters: how many come here is not known, so none that
         comes later is counted, but it can come to itself as any other. */
      | Abs(None, body, env) =>
        if (!List.mem(opened, body.id, ~equal=Int.equal)) {
          let under = look(s, value(s, body, [Args([||]), ...env]));
          ignore(
            go(~opened=[body.id, ...opened], n, [], under): (int, head),
          );
        } else {
          on_endless();
        };
        (n, head);
      | _ => (n, head)
      }
    };
  };
  go(0, then_, look(s, v));
};

let on_the_way = (s, seen: seen): list(closure) => {
  let been = Hash_set.create((module Int));
  let rec of_seen = ({ calls, _ }: seen) =>
    List.concat_map(calls, ~f=of_call)
  and of_call = ({ part, env, _ } as c) =>
    if (Hash_set.mem(been, part.id)) {
      [];
    } else {
      Hash_set.add(been, part.id);
      let below =
        switch (part.form) {
        | Apply(fn, _) => [fn]
        | _ => Part.operands(part)
        };
      [
        c,
        ...List.concat_map(below, ~f=p =>
             of_seen(look(s, value(s, p, env)))
           ),
      ];
    };
  of_seen(seen);
};

let circle = (s, v): list(Part.t) => {
  let found = ref([]);
  let on_look = ({ stuck, _ }: seen) =>
    switch (stuck) {
    | Some(Needs_itself({ circle, _ })) => found := found^ @ circle
    | Some(Misapplied)
    | None => ()
    };
  ignore(at_new(~on_look, s, v): (int, head));
  let rec taken = (part: Part.t) =>
    switch (part.form) {
    | Project(_)
    | Member(_) => [part]
    | Apply(fn, _) => taken(fn)
    /* An entry is taken by no other form. */
    | _ => []
    };
  List.concat_map(found^, ~f=taken);
};

let is_unknown_applied = (s, v): bool => {
  let is_endless = ref(false);
  let why = ref(None);
  let (_, head) =
    at_new(
      ~on_endless=() => is_endless := true,
      ~on_look=({ stuck, _ }) => why := stuck,
      s,
      v,
    );
  switch (head, why^) {
  | (Unknown(_), None | Some(Needs_itself({ only_itself: [], _ }))) =>
    ! is_endless^
  | (Unknown(_), Some(Needs_itself(_) | Misapplied)) => false
  /* Any other head is known. */
  | _ => false
  };
};

let is_contractive = (ctx, ty: Typ.t): bool =>
  switch (Part.of_typ(ty)) {
  | { form: Rec({ body, _ }), _ } as part =>
    let s = scope(~casts=false, ctx);
    let is_contractive = ref(true);
    let not_ = () => is_contractive := false;
    let on_look = ({ stuck, _ }: seen) =>
      switch (stuck) {
      | Some(Needs_itself({ only_itself, _ }))
          when List.exists(only_itself, ~f=phys_equal(Lazy.force(body))) =>
        not_()
      | Some(Needs_itself(_) | Misapplied)
      | None => ()
      };
    ignore(
      at_new(~on_endless=not_, ~on_look, s, value(s, part, [])): (
                                                                   int,
                                                                   head,
                                                                 ),
    );
    is_contractive^;
  /* Only a definition comes back to itself. */
  | _ => true
  };

type use =
  | Idle
  | Compatible
  | Exact;

let uses_of_parameters = (s, ~params, ~entry, fn: value): list(use) => {
  let (n, head) = at_new(s, ~params, ~then_=entry, fn);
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

let kind = (s, v: value): TypKind.t => {
  let rec go = (opened, v) =>
    switch (look(s, v)) {
    | { head: Abs(Some(_), { id, _ }, _), _ }
        when List.mem(opened, id, ~equal=Int.equal) => TypKind.Unknown
    | { head: Abs(Some(n), body, env), _ } =>
      let args = Args(Array.init(n, ~f=i => Unknown_type(New(i))));
      TypKind.arrows(
        List.init(n, ~f=_ => TypKind.Type),
        go([body.id, ...opened], value(s, body, [args, ...env])),
      );
    | { head, _ } => kind_of_head(s, head)
    };
  switch (circle(s, v)) {
  | [] => go([], v)
  | [_, ..._] => Unknown
  };
};

let entries = (tuple: Part.tuple(value)) =>
  List.map(Lazy.force(tuple.entries), ~f=({ value, _ }: Part.entry(value)) =>
    TupleEntry.value(value)
  );

/* The parts of a type that its values hold something of. [`Functions]: whether
   there is a function; [`Equality]: or a type that is hidden; [`Equation]: the
   same in what a signature says that a type is, which is no value. */
type asked = [
  | `Functions
  | `Equality
  | `Equation
];
type obstacle =
  | A_function(value)
  | A_hidden(value)
  | An_abstract(string);

/* RULE. `==` is an error where a value of a function or of an abstract type would
   be compared, or a module that hides a type; in an equation `type T = τ` only
   for an abstract type in τ. */
let obstacle = s => {
  let says = (asked: asked, { head, at, _ }: seen) => {
    let all = List.map(~f=v => In(None, asked, v));
    switch (head) {
    | Arrow(_)
    | Poly(_) when !Poly.equal(asked, `Equation) => [Here(A_function(at))]
    | Arrow(a, Independent(b)) => all([a, b])
    | Arrow(a, At_argument(body, env)) => all([a, under(s, body, env)])
    | Poly(_, body, env)
    | Abs(_, body, env) => all([under(s, body, env)])
    | List(v) => all([v])
    | Prod(tuple) => all(entries(tuple))
    | Sum(ctrs) =>
      List.filter_map(
        ctrs,
        ~f=
          fun
          | ConstructorMap.Variant(_, _, payload) => payload
          | BadEntry(_) => None,
      )
      |> all
    /* A type of the signature that is gone through. It is found there. */
    | Hidden({ root: The(_) | Nobody, _ }, _)
    | Applied(Hidden({ root: The(_) | Nobody, _ }, _), _) => []
    | Hidden(_)
    | Applied(Hidden(_), _) =>
      Poly.equal(asked, `Functions) ? [] : [Here(A_hidden(at))]
    | Applied(_, args) => all(args)
    | Sig({ members, _ }, env) =>
      let value = ty => value(s, ty, inside_of(at, env));
      List.filter_map(members, ~f=((name, member)) =>
        switch (member, asked) {
        | (Part.Value(ty), _) => Some(In(Some(name), asked, value(ty)))
        | (Abstract(_), `Equality) => Some(Here(An_abstract(name)))
        | (Manifest({ body, _ }), `Equality | `Equation) =>
          Some(In(None, `Equation, value(Lazy.force(body))))
        | (Abstract(_), `Functions | `Equation)
        | (Manifest(_), `Functions) => None
        }
      );
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | Variable(_) => []
    };
  };
  nearest_that_says(s, ~says);
};

/* RULE (the page, §5). A type hides one if it is a signature with an abstract
   type, or if one of its modules or tuples hides one. What stands in any other
   type was compared by `~`, where an abstract type meets only an abstract one.
   [by_a_hole]: or if it can once its holes are filled. */
let hides = (~by_a_hole=false, s, v): bool => {
  let says = ((), { head, at, _ }: seen) =>
    switch (head) {
    | Unknown(_) when by_a_hole => [Here()]
    | Sig({ holes, _ }, _) when by_a_hole && (holes.values || holes.types) => [
        Here(),
      ]
    | Sig({ members, _ }, env) =>
      List.filter_map(
        members,
        ~f=
          fun
          | (_, Part.Abstract(_)) => Some(Here())
          | (_, Value(ty)) =>
            Some(In(None, (), value(s, ty, inside_of(at, env))))
          | (_, Manifest(_)) => None,
      )
    | Prod(tuple) => List.map(entries(tuple), ~f=v => In(None, (), v))
    | _ => []
    };
  Option.is_some(nearest_that_says(s, ~says, (), v));
};

/* RULE (the page, §4, one label). The labels around a value end, if its type is no
   tuple of one labeled entry, or if those of this one do. */
let labels_end = (s, v): bool => {
  let says = ((), { head, _ }: seen) =>
    switch (head) {
    | Prod(tuple) =>
      switch (Lazy.force(tuple.entries)) {
      | [{ value: Labeled(_, l, v), _ }] =>
        switch (Label.status(l)) {
        | Named(_) => [In(None, (), v)]
        | NoLabel
        | UnknownLabel => [Here()]
        }
      | [{ value: Unlabeled(_), _ }]
      | []
      | [_, _, ..._] => [Here()]
      }
    /* A value of any other head has no label around it, so they have come to their
       end. A `?` is one too: no label is known of it. */
    | _ => [Here()]
    };
  Option.is_some(nearest_that_says(s, ~says, (), v));
};

/* RULE. A type is one of functions if it is an arrow, or a `?`, which can be one, or a
   `poly` whose body is. The least set: `type F = poly a -> F` is none, and
   `type F(b) = poly a -> F([b])`, which grows, is none either. */
let is_function = (s, v): bool => {
  let says = ((), { head, _ }: seen) =>
    switch (head) {
    | Unknown(_)
    | Arrow(_) => [Here()]
    | Poly(_, body, env) => [In(None, (), under(s, body, env))]
    /* No other type is applied to a value. */
    | _ => []
    };
  Option.is_some(nearest_that_says(s, ~says, (), v));
};

/* A module that a path goes through is none of this type's. */
let may_have_module =
  is_in_tree(
    ~look,
    ~is_open,
    ~in_paths=false,
    ~is_here=
      fun
      | Sig(_) => true
      | _ => false,
  );

let hidden_by = (~through=false, s, ty: Typ.t): (string => option(string)) => {
  let e = look(s, of_typ(s, ty));
  switch (e.head) {
  | Sig(signature, _) => (
      name =>
        switch (Part.type_member(signature, name)) {
        | Some(Abstract(_)) => Some(name)
        | None when through => None
        | Some(Value(_) | Manifest(_))
        | None =>
          Option.bind(entry(s, e, name), ~f=v =>
            List.find(needs(s, v), ~f=({ what, _ }) =>
              equal_needed(what, Of_nobody)
            )
          )
          |> Option.map(~f=({ member, _ }) =>
               Option.value(member, ~default=name)
             )
        }
    )
  /* Only a signature hides a type. */
  | _ => (_ => None)
  };
};
