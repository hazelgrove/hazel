module Typ = TermBase.Typ;

/* A variable that stands for what is not known here: a parameter of a binder
   that was opened, or the module that a signature is read at. */
[@deriving eq]
type unknown =
  /* The parameter, or the self, of a binder around the part that is asked,
     by how many binders further out it is. */
  | Around(int, int)
  | Self_around(int)
  | New(int);

/* A type: a part of what is written, and what the names in it stand for. The
   part is never copied, and nothing is put into it. */
type value =
  | Closure(closure)
  | Unknown_type(unknown)
  /* What two parts make, so no part is it. */
  | Made(head)
and closure = {
  part: Part.t,
  env,
  mutable found: option(head),
  /* What it needs, and in which pass of [needs] that was found. */
  mutable needed: option((int, list(need))),
}
/* For each binder around the part, innermost first. */
and env = list(frame)
and frame =
  | Args(array(value))
  | Self(path)
/* What a type is, once it is reduced: a constructor and its parts, or what no
   rule reduces any further. */
and head =
  | Unknown(TermBase.type_provenance)
  | Atom(Atom.cls)
  | DrvQuoteTy(DrvSort.t)
  | Label(string)
  | Variable(variable)
  | List(value)
  | Arrow(value, value)
  | Prod(list(Part.entry(value)))
  | Sum(ConstructorMap.ordered(value))
  | Abs(option(int), Part.t, env)
  | Poly(option(int), Part.t, env)
  | Sig(Part.signature, env)
  /* An abstract type `P.T`. */
  | Hidden(path, string)
  /* What waits for a variable. */
  | Applied(head, list(value))
  | Projected(head, string)
  | Extended(head, head)
and variable =
  | Named(TyVar.t)
  | Unknown_var(unknown)
/* A path by its first name. [typ]: what is known of the module there, which
   can be a view; None if nothing is. */
and path = {
  root,
  /* The last one first. */
  steps: list(step),
  typ: Lazy.t(option(value)),
}
and root =
  | Module(TyVar.t)
  | The(unknown)
  | Literal(Atom.t)
  | Unfinished(TermBase.type_provenance)
  /* The self of a signature that is no module's, as in `S..T`. */
  | Nobody
and step =
  | Field(string)
  | Argument(path)
  | Types(list(value))
and need = {
  what: needed,
  /* In a path, where a `?` is a constant. */
  exact: bool,
}
and needed =
  | An_unknown(unknown)
  | A_name(TyVar.t);

type looked_for =
  /* The head of a part. */
  | Head(Part.t)
  /* A definition, by its name. */
  | Called(Part.definition)
  /* What `..l`, an extension or a path is of. */
  | Operand;

/* What is found in one context. */
type scope = {
  ctx: Ctx.t,
  casts: bool,
  closed: Hashtbl.t(int, value),
  needs: Hashtbl.t(int, list(need)),
  mutable pass: int,
  /* What was looked for, the last first, back from where the search is. */
  mutable on_the_way: list(looked_for),
  /* The definitions found not to be contractive, by their binders. */
  not_contractive: Hash_set.t(Id.t),
};

let scope = {
  let make = (~casts, ctx) => {
    ctx,
    casts,
    closed: Hashtbl.create((module Int)),
    needs: Hashtbl.create((module Int)),
    pass: 0,
    on_the_way: [],
    not_contractive: Hash_set.create((module Id)),
  };
  let both = ctx => (make(~casts=false, ctx), make(~casts=true, ctx));
  let of_scope = ObjectTable.create();
  let of_empty = both(Ctx.empty);
  (~casts=false, ctx) => {
    let (statics, dynamics) =
      switch (Ctx.normal_scope(ctx)) {
      | [] => of_empty
      | [_, ..._] as entries =>
        ObjectTable.find_or_add(of_scope, entries, () => both(ctx))
      };
    casts ? dynamics : statics;
  };
};

let unknown: head = Unknown(Internal);

let closure = (part, env) =>
  Closure({
    part,
    env,
    found: None,
    needed: None,
  });

/* [part] with [env] for the names in it, or what it only names. */
let value = (s, part: Part.t, env: env): value =>
  switch (part.form, part.around) {
  | (Param(up, i), _) =>
    switch (List.nth(env, up)) {
    | Some(Args(args)) when i < Array.length(args) => args[i]
    | Some(Args(_) | Self(_))
    | None => Made(unknown)
    }
  | (_, []) =>
    Hashtbl.find_or_add(s.closed, part.id, ~default=() => closure(part, []))
  | (_, [_, ..._]) => closure(part, env)
  };

let of_typ = (s, ty: Typ.t) => value(s, Part.of_typ(ty), []);

let step_into = (p: path, step, typ) => {
  ...p,
  steps: [step, ...p.steps],
  typ,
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
      s.on_the_way,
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
        | Called({ binder, _ }) =>
          Hash_set.add(s.not_contractive, TPat.rep_id(binder))
        | Head(_)
        | Operand => (),
    );
  };
};
/* [f] on the way through [step]. Of what [f] was for, an operand leaves nothing
   behind. A head leaves the definitions that it came by: a call needs its
   function and then the body of that. */
let through = (s, step, f) => {
  let before = s.on_the_way;
  s.on_the_way = [step, ...before];
  let after = () => {
    let left =
      switch (step, before) {
      | (Head(_), [_, ..._]) =>
        List.take(
          s.on_the_way,
          List.length(s.on_the_way) - List.length(before),
        )
        |> List.filter(
             ~f=
               fun
               | Called(_) => true
               | Head(_)
               | Operand => false,
           )
      | (Head(_), [])
      | (Operand | Called(_), _) => []
      };
    s.on_the_way = left @ before;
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
      ~f=() => through(s, Head(part), () => reduce(s, part, env)),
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
and reduce = (s, part: Part.t, env: env): outcome => {
  let here = part => value(s, part, env);
  let whole = part =>
    switch (find(s, part, env)) {
    | Done(head) => head
    | Is(v) => head_of(s, v)
    };
  let operand = part => through(s, Operand, () => whole(part));
  switch (part.form) {
  | Unknown(p) => Done(Unknown(p))
  | Atom(c) => Done(Atom(c))
  | DrvQuoteTy(q) => Done(DrvQuoteTy(q))
  | Label(l) => Done(Label(l))
  | List(ty) => Done(List(here(ty)))
  | Arrow(a, b) => Done(Arrow(here(a), here(b)))
  | Prod(entries) =>
    Done(
      Prod(
        List.map(entries, ~f=({ value, closed }: Part.entry(Part.t)) =>
          {
            Part.value: TupleEntry.map(here, value),
            closed,
          }
        ),
      ),
    )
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
    | Some(Abstract | Called(_))
    | None => Done(Variable(Named(x)))
    }
  | Rec(d) => body(s, 0, d, env)
  | Again(up, d) =>
    s.on_the_way = [Called(d), ...s.on_the_way];
    body(s, up, d, env);
  | Own(up, name) =>
    switch (List.nth(env, up)) {
    | Some(Self(p)) => member(s, env, p, name)
    | Some(Args(_))
    | None => Done(Unknown(Internal))
    }
  /* What its signature says is not known. */
  | Outside(up, TypeRoot(name) | ValueRoot(name)) =>
    Done(
      Hidden(
        {
          root: The(Self_around(up + List.length(env))),
          steps: [],
          typ: lazy(None),
        },
        name,
      ),
    )
  | Apply(fn, args) =>
    let fn = whole(fn);
    let args = List.map(args, ~f=here);
    switch (apply(fn, args)) {
    | Some((body, own)) =>
      switch (find(s, body, own)) {
      | Done(_) as head => head
      | Is(v) => inside(s, env, v)
      }
    | None =>
      switch (fn) {
      | Unknown(_) => Done(fn)
      | _ => Done(Applied(fn, args))
      }
    };
  | Project(e, name) =>
    let e = operand(e);
    switch (entry(s, e, name)) {
    | Some(v) => inside(s, env, v)
    | None =>
      switch (e) {
      | Unknown(_) => Done(e)
      | _ => Done(Projected(e, name))
      }
    };
  | Extend(a, b) =>
    let (a, b) = (operand(a), operand(b));
    switch (a, b) {
    | (Prod(left), Prod(right)) =>
      switch (extension(left, right)) {
      | Some(entries) => Done(Prod(entries))
      | None => Done(Extended(a, b))
      }
    | (Unknown(_), _) => Done(a)
    | (_, Unknown(_)) => Done(b)
    | _ => Done(Extended(a, b))
    };
  | Member(p, name) =>
    let p = path(s, p, env);
    member(s, env, p, name);
  | Type_of(p) =>
    switch (Lazy.force(path(s, p, env).typ)) {
    | Some(v) => inside(s, env, v)
    | None => Done(Unknown(Internal))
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
  | Prod(entries) =>
    switch (
      List.find(entries, ~f=({ value, _ }: Part.entry(value)) =>
        Option.equal(
          String.equal,
          TupleEntry.known_label_name(value),
          Some(name),
        )
      )
    ) {
    | Some({ value, _ }) => Some(TupleEntry.value(value))
    | None => List.exists(entries, ~f=is_open) ? Some(Made(unknown)) : None
    }
  | Sig(signature, env) =>
    let nobody = {
      root: Nobody,
      steps: [],
      typ: lazy(Some(Made(e))),
    };
    let inside = [Self(nobody), ...env];
    switch (Part.type_member(signature, name)) {
    | Some(Manifest({ body, _ })) =>
      Some(value(s, Lazy.force(body), inside))
    | Some(Abstract(_)) => Some(Made(Hidden(nobody, name)))
    | Some(Value(_))
    | None =>
      Part.value_member(signature, name)
      |> Option.map(~f=ty => value(s, ty, inside))
    };
  | _ => None
  }
and is_open = ({ value, closed }: Part.entry(value)) =>
  !closed || TupleEntry.label_unknown(value)
and extension = (left, right) => {
  let entries = List.map(~f=({ value, _ }: Part.entry(value)) => value);
  let is_open_entry = entry =>
    List.exists(left @ right, ~f=(e: Part.entry(value)) =>
      phys_equal(e.value, entry) && is_open(e)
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
  through(s, Operand, () => Option.map(Lazy.force(p.typ), ~f=head_of(s)))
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
    | Some(Abstract(_)) => Done(Hidden(p, name))
    | Some(Value(_))
    | None => Done(unknown)
    }
  | None =>
    switch (type_at(s, p)) {
    | Some(Unknown(_) as head) => Done(head)
    | Some(_)
    | None => Done(Hidden(p, name))
    }
  }
/* A path by its first name. */
and path = (s, p: Part.path, env: env): path => {
  let known = typ => lazy(Some(typ));
  let part = part => value(s, part, env);
  switch (p) {
  | Root(x) => module_named(s, x)
  | Literal(a) => {
      root: Literal(a),
      steps: [],
      typ: lazy(None),
    }
  | Unfinished(p) => {
      root: Unfinished(p),
      steps: [],
      typ: known(Made(Unknown(p))),
    }
  | Sibling(up, name) =>
    switch (List.nth(env, up)) {
    | Some(Self(p)) => field(s, p, name)
    | Some(Args(_))
    | None => {
        root: The(Self_around(up)),
        steps: [Field(name)],
        typ: lazy(None),
      }
    }
  | Select(p, name) => field(s, path(s, p, env), name)
  | Narrow(p, signature) => {
      ...path(s, p, env),
      typ: known(part(signature)),
    }
  | Call(f, x) =>
    let f = path(s, f, env);
    step_into(
      f,
      Argument(path(s, x, env)),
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
    let p = path(s, p, env);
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
}
/* The module [x], or the one that it is a second name of. */
and module_named = (s, x) =>
  switch (Ctx.lookup_var_named(s.ctx, x)) {
  | None => {
      root: Module(x),
      steps: [],
      typ: lazy(None),
    }
  | Some({ typ, stands_for, _ }) =>
    let typ = lazy(Some(of_typ(s, typ)));
    switch (Option.bind(stands_for, ~f=path_of_typ(s))) {
    | Some(first) => {
        ...first,
        typ,
      }
    | None => {
        root: Module(x),
        steps: [],
        typ,
      }
    };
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
  step_into(p, Field(name), typ);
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
        Self({
          root: The(Self_around(up)),
          steps: [],
          typ: lazy(Some(value(s, Lazy.force(signature), rest))),
        }),
        ...rest,
      ];
    };
  go(0, part.around);
};

let equal_needed = (a, b) =>
  switch (a, b) {
  | (An_unknown(a), An_unknown(b)) => equal_unknown(a, b)
  | (A_name(a), A_name(b)) => TyVar.equal(a, b)
  | (An_unknown(_), A_name(_))
  | (A_name(_), An_unknown(_)) => false
  };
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
    switch (Hashtbl.find(s.needs, part.id), Hashtbl.find(so_far, part.id)) {
    | (Some(needs), _)
    | (None, Some(needs)) => needs
    | (None, None) =>
      parts := [part, ...parts^];
      Hashtbl.set(so_far, ~key=part.id, ~data=[]);
      changed := true;
      [];
    };
  let named = (~exact=false, what) => [
    {
      what,
      exact,
    },
  ];
  let union = lists => List.fold(List.concat(lists), ~init=[], ~f=add);
  let rec of_value = v =>
    switch (v) {
    | Unknown_type(x) => named(An_unknown(x))
    | Made(head) => of_head(head)
    | Closure({ needed: Some((pass, needs)), _ })
        when pass == s.pass || pass == for_good => needs
    | Closure({ part, env, _ } as c) =>
      let needs = at(env, of_part(part));
      c.needed = Some((s.pass, needs));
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
      | An_unknown(New(_))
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
        | An_unknown(New(_))
        | A_name(_) => Some(need)
        };
      },
    )
    |> at(env)
  and all = vs => union(List.map(vs, ~f=of_value))
  and of_head = (head: head) =>
    switch (head) {
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_) => []
    | Variable(Named(x)) => named(A_name(x))
    | Variable(Unknown_var(x)) => named(An_unknown(x))
    | List(v) => of_value(v)
    | Arrow(a, b) => all([a, b])
    | Prod(entries) =>
      all(
        List.map(entries, ~f=({ value, _ }: Part.entry(value)) =>
          TupleEntry.value(value)
        ),
      )
    | Sum(ctrs) =>
      all(
        List.filter_map(
          ctrs,
          ~f=
            fun
            | ConstructorMap.Variant(_, _, v) => v
            | BadEntry(v) => Some(v),
        ),
      )
    | Abs(_, body, env)
    | Poly(_, body, env) => under(body, env)
    | Sig({ members, mentions, _ }, env) =>
      let of_member = ((_, member: Part.member)) =>
        switch (member) {
        | Value(ty) => under(ty, env)
        | Manifest({ body, _ }) => under(Lazy.force(body), env)
        | Abstract(_) => []
        };
      /* In a program a hole fits any members. When it runs, a cast can rely
         on one only where both types have it. */
      let of_holes =
        s.casts ? List.map(mentions, ~f=ty => exactly(under(ty, env))) : [];
      union(List.map(members, ~f=of_member) @ of_holes);
    | Hidden(p, _) => of_path(p)
    | Applied(fn, args) => union([of_head(fn), all(args)])
    | Projected(e, _) => of_head(e)
    | Extended(a, b) => union([of_head(a), of_head(b)])
    }
  and of_path = ({ root, steps, _ }) => {
    let of_root =
      switch (root) {
      | Module(x) => named(~exact=true, A_name(x))
      | The(x) => named(~exact=true, An_unknown(x))
      | Literal(_)
      | Unfinished(_)
      | Nobody => []
      };
    let of_step =
      fun
      | Field(_) => []
      | Argument(p) => of_path(p)
      | Types(args) => exactly(all(args));
    union([of_root, ...List.map(steps, ~f=of_step)]);
  };
  let rec settle = () => {
    s.pass = s.pass + 1;
    changed := false;
    let found = of_value(v);
    List.iter(
      parts^,
      ~f=part => {
        let before = Hashtbl.find_exn(so_far, part.id);
        let head = head_of(s, closure(part, around(s, part)));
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
  Hashtbl.iteri(so_far, ~f=(~key, ~data) =>
    Hashtbl.set(s.needs, ~key, ~data)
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
  | { form: Rec({ binder, _ }), _ } as part =>
    let s = scope(~casts=false, ctx);
    let not_ = () => Hash_set.add(s.not_contractive, TPat.rep_id(binder));
    ignore(at_new(~on_endless=not_, s, value(s, part, [])): (int, head));
    !Hash_set.mem(s.not_contractive, TPat.rep_id(binder));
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
