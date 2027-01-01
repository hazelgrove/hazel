/* Read definitions back as types and reduce a type to its outer form. */

open Util;
open OptUtil.Syntax;
open TypSyntax;
open TypSubstitution;
open TypBinding;
open TypDisplay;

/* What a type application is of, under all its arguments, and these, the first
   given first: `T` and `[(a, b), c]` for `T(a, b)(c)`. Argument groups stay
   whole, as each is a beta step of its own. A type that is no application is its
   own head. Parentheses and folds around a callee are looked through. */
let head_and_args = (ty: t): (t, list(t)) => {
  let rec go = (ty, args) =>
    switch (written_term(ty)) {
    | TypParamAp(fn, arg) => go(fn, [arg, ...args])
    | Parens(ty)
    | Projector(_, ty) => go(ty, args)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | Arrow(_)
    | Sum(_)
    | Prod(_)
    | Deferral
    | Label(_)
    | Rec(_)
    | Poly(_)
    | Path(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | TypAbs(_)
    | TypTuple(_)
    | Sig(_)
    | TypeMember(_) => (ty, args)
    };
  go(ty, []);
};
let callee = (ty: t): t => fst(head_and_args(ty));

let selection = (ty: t) =>
  switch (written_term(ty)) {
  | Path(Select(_, kind, _)) => Some(kind)
  | _ => None
  };

/* A module slot and a type slot of the same name are different demands. */
let reproject = (ty: t, operand, label): t =>
  with_term(
    ty,
    switch (selection(ty)) {
    | Some(kind) => Path(Select(operand, kind, label))
    | None => ProdProjection(operand, label)
    },
  );

let fast_equal = Equality.semantic.typ;
/* Binder identity and literal value for the value parts of a path.
   Only explicit type arguments admit type equality, including aliases. */
let same_path = (~same_type, a, b) => {
  let comparisons = lazy(TypWalk.visits());
  let rec same = (a, b) =>
    phys_equal(a, b)
    || (
      switch (written_term(a), written_term(b)) {
      | (Path(Select(p, k, l)), Path(Select(q, j, r))) =>
        Grammar.equal_selection(k, j) && Label.equal(l, r) && same(p, q)
      | (Prod(xs), Prod(ys)) =>
        List.equal(
          (x, y) =>
            Option.value(TupleEntry.labels_agree(x, y), ~default=false)
            && same(TupleEntry.value(x), TupleEntry.value(y)),
          xs,
          ys,
        )
      | (Path(Call(f, x)), Path(Call(g, y))) =>
        TypWalk.visit_pair(Lazy.force(comparisons), a, b, () =>
          same(f, g) && same(x, y)
        )
      | (Path(Instantiate(f, x)), Path(Instantiate(g, y))) =>
        same(f, g) && same_type(x, y)
      | (Path(Hidden(h)), Path(Hidden(k))) => Thing.equal(h.thing, k.thing)
      | _ => fast_equal(a, b)
      }
    );
  same(a, b);
};

let fast_equal_with_annotations = Equality.semantic_with_annotations.typ;
let equal_with_annotations = Equality.syntactic_with_annotations.typ;

/* Looking up all the labels of one product, even missing ones, should
   take one pass. VALID for the lifetime of the immutable list. */
let lookup_entry:
  (list(TupleEntry.t(t)), string) =>
  (option((int, TupleEntry.t(t))), bool) = {
  let products = ObjectTable.create();
  let index = entries => {
    let by_name = Hashtbl.create((module String));
    let opened =
      List.foldi(entries, ~init=false, ~f=(i, opened, entry) =>
        switch (TupleEntry.known_label_name(entry)) {
        | Some(name) =>
          ignore(Hashtbl.add(by_name, ~key=name, ~data=(i, entry)));
          opened;
        | None => opened || is_open_entry(entry)
        }
      );
    (by_name, opened);
  };
  (entries, label) =>
    switch (entries) {
    | [] => (None, false)
    | [entry] => (
        LabeledTuple.find_label(TupleEntry.get_label, entries, label)
        |> Option.map(~f=e => (0, e)),
        is_open_entry(entry),
      )
    | [_, _, ..._] =>
      let (by_name, opened) =
        ObjectTable.find_or_add(products, entries, () => index(entries));
      (Hashtbl.find(by_name, label), opened);
    };
};

let project_entry = (entries, label) =>
  Option.map(fst(lookup_entry(entries, label)), ~f=snd);

/* One product is the head of each type that names it. VALID as above. */
let without_repeated_labels = {
  let kept = ObjectTable.create();
  (entries: list(TupleEntry.t(t))) =>
    switch (entries) {
    | [] => []
    | [_, ..._] =>
      ObjectTable.find_or_add(kept, entries, () =>
        TupleEntry.without_repeated_labels(entries)
      )
    };
};

let project_type_at = (tys, label) =>
  switch (lookup_entry(tys, label)) {
  | (Some((i, entry)), _) => Some((Some(i), TupleEntry.value(entry)))
  | (None, true) => Some((None, Unknown(Internal) |> temp))
  | (None, false) => None
  };

let project_type = (tys, label) =>
  Option.map(project_type_at(tys, label), ~f=snd);

/* Drop `_=` on products of 2+ entries, keeping `?` closed as `(?)`. */
let drop_explicit_nonlabel = (entries: list(TupleEntry.t(t))) =>
  TupleEntry.drop_explicit_nonlabel(
    ~on_drop=
      ty => Option.is_some(entry_unknown(ty)) ? Parens(ty) |> temp : ty,
    entries,
  );

let product_extension =
    (tys1: list(TupleEntry.t(t)), tys2: list(TupleEntry.t(t))): option(t) =>
  TupleEntry.extension_may_collide(~label_unknown=is_open_entry, tys1, tys2)
    ? None
    : Some(
        Prod(TupleEntry.extension(tys1, tys2) |> drop_explicit_nonlabel)
        |> temp,
      );

[@deriving show({ with_path: false })]
type alias_def =
  | Plain
  | Recursive(t);

let recurs = (tp, body) =>
  Option.exists(TPat.tyvar_of_utpat(tp), ~f=name =>
    List.mem(free_vars(body), name, ~equal=TyVar.equal)
  );
let recursive_def = (tpat: TPat.t, def: t): alias_def =>
  recurs(tpat, def) ? Recursive(Rec(tpat, def) |> temp) : Plain;

let names_beside = (ctx: Ctx.t, tys: list(t)): names =>
  names_of_occurrences(
    ~beside=no_names,
    ctx,
    lazy(
      List.concat_map(
        tys,
        ~f=ty => {
          let ty = cut_to_show(as_displayed(ty));
          occurrences_among(ctx, [ty], ty);
        },
      )
    ),
  );

/* A name or a path as written (`T`, `M.T`), for what it stands for to be called
   by; None for any other type. */
let rec name_of = (ty: t): option(t) =>
  switch (written_term(ty)) {
  | Var(x) => Some(Var(x) |> temp)
  | Parens(ty)
  | Projector(_, ty) => name_of(ty)
  | Path(Select(ty, kind, { term: Label(label), _ })) =>
    prefix_name(ty) |> Option.map(~f=ty => project(~last=kind, ty, [label]))
  | ProdProjection(ty, { term: Label(label), _ }) =>
    prefix_name(ty)
    |> Option.map(~f=ty =>
         ProdProjection(ty, Label.temp(Label(label))) |> temp
       )
  /* A member of a type written out, or by where it is in a signature, has no
     name that could be shown further out. */
  | _ => None
  }
/* A final application has its arguments recorded separately. One below
   a projection, as in F(Int).T, is part of the name itself. */
and prefix_name = (ty: t): option(t) =>
  switch (written_term(ty)) {
  | Path(Call(_) | Instantiate(_) | Narrow(_)) => Some(ty)
  /* Nobody can read it: a place in scope is shown for it (spelled_path). */
  | Path(Hidden(_)) => Some(ty)
  | TypParamAp(f, arg) =>
    let+ f = prefix_name(f);
    /* The H of R(H)..slot names a binding just as R does. A normal form
       shared by two uses must not remember which occurrence named it
       first. Keep the binding, even when H was an abstract type. */
    let arg =
      switch (written_term(arg)) {
      | Var(x) => temp(Var(x))
      | _ => arg
      };
    TypParamAp(f, arg) |> temp;
  | Parens(t)
  | Projector(_, t) => prefix_name(t)
  | _ => name_of(ty)
  };

/* Replace a checked prefix. The suffix keeps its own steps and
   arguments, including any change of namespace. */
let rebase = (~find, path: t): option(t) => {
  let rebased =
    TypWalk.map_value_path(
      (below, p) => Option.value_or_thunk(find(p), ~default=() => below(p)),
      path,
    );
  Option.some_if(!phys_equal(path, rebased), rebased);
};

/* What a type is called that is written as [name] where ctx is in scope: that,
   and the path that stays where another name of the module ends. */
let called_by = (ctx: Ctx.t, name: t): list(IdTagged.IdTag.called) => {
  let canonical = spelled_path(~at=ctx, ctx, name);
  /* One that has no place in scope is no name to be shown. */
  let is_name =
    !phys_equal(canonical, name)
    && List.is_empty(TypWalk.hidden_in(canonical));
  List.map(is_name ? [name, canonical] : [name], ~f=name =>
    {
      IdTagged.IdTag.name,
      args: [],
    }
  );
};

/* The argument of a type application with these slots. */
let argument_group = (slots: list(t)): t =>
  switch (slots) {
  | [slot] => slot
  | _ => TypTuple(slots) |> temp
  };

/* [v] as one type again: the part as it is written, with what the names in it
   stand for put in their places. A definition that the scope has a name for goes
   by that name, and a path by the names that it was written with.

   VALID in the scope that it is kept with: another can have a name for a
   definition, or none, of which [v] has the text. */
let rec typ_of = (s: Definition.scope, v: Definition.value): t =>
  switch (v) {
  | Closure({ typ: Some((scope, ty)), _ })
      when phys_equal(scope, Ctx.normal_scope(s.ctx)) => ty
  | Closure(c) =>
    let ty = put_in(s, c);
    c.typ = Some((Ctx.normal_scope(s.ctx), ty));
    ty;
  | Unknown_type(_) => temp(Unknown(Internal))
  | Made(head) => typ_of_head(s, head)
  }
and put_in = (s, { part, env, _ }: Definition.closure): t => {
  let { depth, bound, signatures, this }: Part.named_around = part.names;
  let frame = (binder_depth): Definition.frame =>
    switch (List.nth(env, depth - binder_depth - 1)) {
    | Some(frame) => frame
    | None => Part.impossible("a name without its binder")
    };
  let further_in = (by, ty) =>
    by == 0 || !needs_owner(ty) ? ty : further_in(~by, ty);
  let stands_for = (binder_depth, named: Part.named) =>
    switch (named) {
    | A_param(i) =>
      switch (frame(binder_depth)) {
      | Args(args) => typ_of(s, args[i])
      | Self(_) => Part.impossible("a parameter without its binder")
      }
    | A_definition(d) =>
      typ_of_definition(s, d, List.drop(env, depth - binder_depth))
    };
  let (binders, args) =
    (Ctx.TyVarMap.is_empty(bound) ? [] : mentioned_vars(part.typ))
    |> List.filter_map(~f=x =>
         Ctx.TyVarMap.find(bound, x)
         |> Option.map(~f=((binder_depth, named)) =>
              (
                TPat.temp(Var(x)),
                stands_for(binder_depth, named)
                |> further_in(List.length(signatures)),
              )
            )
       )
    |> List.unzip;
  let ty =
    List.is_empty(args) ? part.typ : subst_many(args, binders, part.typ);
  let ty =
    switch (Option.map(this, ~f=frame)) {
    | Some(Self(p)) when TypWalk.holds_this(ty) =>
      let this =
        further_in(List.length(signatures), typ_of_path(s, p.called));
      TypWalk.map_roots(at_this(this), ty);
    | Some(Self(_))
    | None => ty
    | Some(Args(_)) => Part.impossible("a thing that is no module")
    };
  if (List.is_empty(signatures) || !needs_owner(ty)) {
    ty;
  } else {
    map_refs_out(
      ~after=(_, t) => t,
      ~f=
        (~out, { up, root }, ty) =>
          switch (List.nth(signatures, out)) {
          | None =>
            with_term(
              ty,
              TypeMember({
                up: up - List.length(signatures),
                root,
              }),
            )
          | Some(binder_depth) =>
            switch (frame(binder_depth)) {
            | Self(p) =>
              switch (owner(s, p)) {
              | Some((kind, owner)) =>
                let owner = further_in(up - out, owner);
                switch (kind, root) {
                | (`Module, TypeRoot(name)) => project(owner, [name])
                | (`Module, ValueRoot(name)) =>
                  project(~last=ModuleStep, owner, [name])
                | (`Signature, TypeRoot(name) | ValueRoot(name)) =>
                  ProdProjection(owner, Label.temp(Label(name))) |> temp
                };
              | None => ty
              }
            | Args(_) => Part.impossible("a member without its signature")
            }
          },
      ty,
    );
  };
}
/* The module that a member is of, or the signature, where it is of no module.
   None for one that is only thought of. */
and owner = (s, p: Definition.path) =>
  switch (p.called) {
  | Itself(Nobody) =>
    Option.map(Lazy.force(p.typ), ~f=v => (`Signature, typ_of(s, v)))
  | Itself(The(_)) => None
  | called => Some((`Module, typ_of_path(s, called)))
  }
and typ_of_path = (s, called: Definition.called): t =>
  switch (called) {
  | Itself(Module(x)) => temp(Var(x))
  | Itself(Literal(a)) => temp(Path(Literal(a)))
  | Itself(Tuple(es)) =>
    temp(
      Prod(
        List.map(
          es,
          ~f=
            TupleEntry.map((p: Definition.path) => typ_of_path(s, p.called)),
        ),
      ),
    )
  | Itself(Ended(it)) => temp(Path(Hidden(it)))
  | Itself(Unfinished(p)) => temp(Unknown(p))
  | Field_of(Itself(The(Self_outside(up))), name) =>
    temp(
      TypeMember({
        up,
        root: ValueRoot(name),
      }),
    )
  | Itself(The(_) | Nobody) => temp(Unknown(Internal))
  | Field_of(p, name) =>
    project(~last=ModuleStep, typ_of_path(s, p), [name])
  | Call_of(f, x) =>
    temp(Path(Call(typ_of_path(s, f), typ_of_path(s, x))))
  | Types_of(p, args) =>
    let args = argument_group(List.map(args, ~f=typ_of(s)));
    temp(Path(Instantiate(typ_of_path(s, p), args)));
  | View_of(p, signature) =>
    temp(Path(Narrow(typ_of_path(s, p), typ_of(s, signature))))
  }
and typ_of_definition = (s, d: Part.definition, env): t =>
  switch (TPat.tyvar_of_utpat(d.binder), d.whole) {
  | (_, None) => Part.impossible("a member that goes by its name")
  | (name, Some(whole)) =>
    let whole = Lazy.force(whole);
    switch (name) {
    | Some(x)
        when
          Option.exists(Ctx.lookup_alias(s.ctx, x), ~f=ty =>
            phys_equal(Part.of_typ(ty), whole)
          ) =>
      temp(Var(x))
    | Some(_)
    | None => typ_of(s, Definition.value(s, whole, env))
    };
  }
/* What no part is. */
and typ_of_head = (s, head: Definition.head): t => {
  let of_value = typ_of(s);
  switch (head) {
  | Unknown(p) => temp(Unknown(p))
  | Atom(c) => temp(Atom(c))
  | DrvQuoteTy(q) => temp(DrvQuoteTy(q))
  | Label(l) => temp(Label(l))
  | Variable(Named(x)) => temp(Var(x))
  | Variable(Unknown_var(_)) => temp(Unknown(Internal))
  | List(v) => temp(List(of_value(v)))
  | Arrow(a, b) => temp(Arrow(of_value(a), of_value(b)))
  | Prod({ entries, _ }) =>
    let entry = ({ value, closed }: Part.entry(Definition.value)) =>
      closed_if(closed, TupleEntry.map(of_value, value));
    temp(Prod(List.map(Lazy.force(entries), ~f=entry)));
  | Sum(ctrs) => temp(Sum(ConstructorMap.map_preserving(of_value, ctrs)))
  | Hidden(p, name) =>
    switch (owner(s, p)) {
    | Some((`Module, owner)) => project(owner, [name])
    | Some((`Signature, _)) => temp(Unknown(Internal))
    | None =>
      switch (p) {
      | { root: The(Self_outside(up)), steps: [], _ } =>
        temp(
          TypeMember({
            up,
            root: TypeRoot(name),
          }),
        )
      | _ => temp(Unknown(Internal))
      }
    }
  | Applied(fn, args) =>
    temp(
      TypParamAp(
        typ_of_head(s, fn),
        argument_group(List.map(args, ~f=of_value)),
      ),
    )
  /* They stand where they are written. */
  | Abs(_)
  | Poly(_)
  | Sig(_) => Part.impossible("a binder that is not written")
  };
};

/* A call can need the view that was written on an argument to be read back. */
let has_arguments_or_view = ty =>
  switch (written_term(ty)) {
  | Path(Call(_) | Instantiate(_) | Narrow(_)) => true
  /* A root or a selection has no arguments of its own. */
  | _ => false
  };

/* The one path to a thing (Definition.path), whatever names lead to it. */
let canonical_path = {
  let is_first = (s, path) =>
    Option.is_some(ObjectTable.find(Definition.first_names(s, path), path));
  let first = (s, path) => {
    ObjectTable.set(Definition.first_names(s, path), path, ());
    path;
  };
  /* A path can have one argument in many places, as `f(p, p)` for p that is such a
     call too. It stays one object, here and in what is known by it. */
  let written = s => {
    let paths = ObjectTable.create();
    let rec written = ({ root, steps, known_as, _ } as p: Definition.path) =>
      ObjectTable.find_or_add(paths, p, () =>
        switch (Option.filter(known_as, ~f=is_first(s))) {
        | Some(path) => path
        | None =>
          let start =
            switch (root) {
            | Tuple(es) =>
              temp(Prod(List.map(es, ~f=TupleEntry.map(written))))
            | _ => typ_of_path(s, Itself(root))
            };
          List.fold_right(steps, ~init=start, ~f=(step, p) =>
            switch (step) {
            | Field(name) => project(~last=ModuleStep, p, [name])
            | Argument(x, _) => temp(Path(Call(p, written(x))))
            | Types(args) =>
              let ty = argument_group(List.map(args, ~f=typ_of(s)));
              temp(Path(Instantiate(p, ty)));
            }
          )
          |> first(s);
        }
      );
    written;
  };
  let canonical = (s, path: t): t =>
    switch (
      Definition.path_of_typ(s, path)
      |> Option.map(~f=p =>
           Definition.is_open(s, p)
             ? temp(Unknown(Internal)) : written(s, p)
         )
    ) {
    | Some(it) when !equal(it, path) =>
      if (has_arguments_or_view(path)) {
        let called: IdTagged.IdTag.called = {
          name: path,
          args: [],
        };
        first(s, IdTagged.with_called([called], it));
      } else {
        it;
      }
    | Some(_) => first(s, path)
    | None => path
    };
  (ctx: Ctx.t, path) => {
    let s = Definition.scope(ctx);
    is_first(s, path) ? path : canonical(s, path);
  };
};

let look = (ctx: Ctx.t, ty: t): (Definition.scope, Definition.seen) => {
  let s = Definition.scope(ctx);
  (s, Definition.look(s, Definition.of_typ(s, ty)));
};

let read_head = (s, seen: Definition.seen): t => {
  let head = typ_of(s, seen.at);
  switch (written_term(head)) {
  /* Part reads a deferral outside an argument slot as an empty hole. */
  | Deferral
  /* A malformed path or a projection by a hole can be read as `?`. */
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypParamAp(_)
      when
        switch (seen.head) {
        | Unknown(_) => true
        | _ => false
        } =>
    typ_of_head(s, seen.head)
  | Prod(ts) =>
    let kept = without_repeated_labels(ts);
    phys_equal(kept, ts) ? head : with_term(head, Prod(kept));
  | _ => head
  };
};

/* RULE. `τ ⇓ ω`, the only normal form: [ty] reduced until no rule applies at the
   head (Definition.look), with its parts as they are. A type whose definition is
   not contractive, or an operand of `..l` that is no tuple and no signature, is
   an error where it is written, and `?`. */
let head = (ctx: Ctx.t, ty: t): t =>
  switch (written_term(ty)) {
  /* A program that runs has type variables that no context binds. */
  | Var(x) when !is_bound(ctx, x) => ty
  | _ =>
    let (s, seen) = look(ctx, ty);
    read_head(s, seen);
  };

/* What a reduced part was: whether it calls a definition, and not only stands for
   another type, or for two that are put together. */
let is_call = (c: Definition.closure): bool =>
  switch (c.part.form) {
  | Rec(_)
  | Again(_)
  | Apply(_)
  | Project(_)
  | Member(_)
  | Own(_) => true
  | Name(_)
  | Param(_)
  | Type_of(_)
  | Extend(_)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | Outside(_)
  | List(_)
  | Arrow(_)
  | Prod(_)
  | Sum(_)
  | Abs(_)
  | Poly(_)
  | Sig(_) => false
  };

/* The last call `D(σ̄)` on the way to the head of [ty], by which constructors are
   looked up, or the head if there is none. */
let last_call = (ctx: Ctx.t, ty: t): t => {
  let (s, seen) = look(ctx, ty);
  switch (List.filter(List.rev(seen.calls), ~f=is_call)) {
  /* The definition of a member, which the path calls. */
  | [
      { part: { form: Rec(_), _ }, _ },
      { part: { form: Member(_), _ }, _ } as c,
      ..._,
    ]
  | [c, ..._] => typ_of(s, Closure(c))
  | [] => typ_of(s, seen.at)
  };
};

/* The calls on the way to the head of [ty], the first first. */
let calls = (ctx, ty): list(t) => {
  let (s, seen) = look(ctx, ty);
  List.map(seen.calls, ~f=c => typ_of(s, Closure(c)));
};

/* The first call that comes back to itself is what a type is written as
   (normalize). The first, as a later one can be another at each step: `T(Int)` is
   last called an S for `type T = rec R -> abs a -> rec S -> + One(R([a])) + Two(S)`. */
let recursive_call = Question.recursive_call;
let folded = (ctx: Ctx.t, ty: t): option(t) => {
  let (s, seen) = look(ctx, ty);
  recursive_call(s, seen) |> Option.map(~f=c => typ_of(s, Closure(c)));
};

/* The head, but for a type that comes back to itself the call that does. */
let folded_head = (ctx: Ctx.t, ty: t): t =>
  Option.value_or_thunk(folded(ctx, ty), ~default=() => head(ctx, ty));

/* Where the definition is written that [ty] comes back to, None if it does not.
   The same at whatever arguments, so a walk down a type meets it again. */
let recursive_site = (ctx: Ctx.t, ty: t): option(Id.t) => {
  let (s, seen) = look(ctx, ty);
  recursive_call(s, seen)
  |> Option.map(~f=(call: Definition.closure) =>
       switch (seen.at) {
       | Closure(c) => rep_id(c.part.typ)
       /* Two types put together: no place has it. */
       | Unknown_type(_)
       | Made(_) => rep_id(call.part.typ)
       }
     );
};

/* The recursive types that paths on the way to the head of [ty] name, `M.Tree` for
   that of `type Tree(a) = …` in M. Its definition calls it by a name that means it
   there only, and it is written out for that. */
let named_by_path = (ctx, ty): list((t, list(IdTagged.IdTag.called))) => {
  let (s, seen) = look(ctx, ty);
  let rec go = (calls: list(Definition.closure)) =>
    switch (calls) {
    | [{ part: { form: Member(_), _ }, _ } as by, ...rest] =>
      switch (rest, name_of(typ_of(s, Closure(by)))) {
      | ([{ part: { form: Rec(_), _ }, _ } as it, ..._], Some(name)) => [
          (typ_of(s, Closure(it)), called_by(ctx, name)),
          ...go(rest),
        ]
      | _ => go(rest)
      }
    | [{ part: { form: Apply(fn, _), _ }, env, _ }, ...rest] =>
      go(Definition.look(s, Definition.value(s, fn, env)).calls) @ go(rest)
    | [_, ...rest] => go(rest)
    | [] => []
    };
  go(seen.calls);
};
/* The head, with the names that these have. */
let head_by_path = (ctx, ty): t => {
  let ty' = head(ctx, ty);
  switch (named_by_path(ctx, ty)) {
  | [] => ty'
  | [_, ..._] as by_path =>
    map_term(
      ~f_typ=
        TypWalk.once((continue, ty) =>
          switch (written_term(ty)) {
          | Rec(_) =>
            switch (List.find(by_path, ~f=((it, _)) => fast_equal(it, ty))) {
            | Some((_, names)) => also_called(names, ty)
            | None => continue(ty)
            }
          | _ => continue(ty)
          }
        ),
      ty',
    )
  };
};

/* The head as the definition of [ty] writes it, through names and projections:
   None if a type function is applied on the way, also to what an entry is of. */
let written_head = (ctx: Ctx.t, ty: t): option(t) => {
  let (s, seen) = look(ctx, ty);
  let is_applied =
    List.exists(Definition.on_the_way(s, seen), ~f=({ part, _ }) =>
      switch (part.form) {
      | Apply(_) => true
      | _ => false
      }
    );
  Option.some_if(!is_applied, head_by_path(ctx, ty));
};

/* The uses of the type variable [x], or of an application of it, that an operand of
   `..l` or of an extension on the way to the head of [ty] comes to, and that head.
   Each as it is found, and as the operand is written: one that takes the rest of a
   deferral, `A(s, _)(t)`, is written nowhere else. */
let operands_of_variable =
    (ctx: Ctx.t, x: TyVar.t, ty: t): (list(list(t)), t) => {
  let (s, seen) = look(ctx, ty);
  let rec is_of_x: Definition.head => bool =
    fun
    | Variable(Named(y)) => TyVar.equal(x, y)
    | Applied(fn, _) => is_of_x(fn)
    /* No other head is a variable's. */
    | _ => false;
  let operands = ({ part, env, _ }: Definition.closure) =>
    switch (part.form) {
    | Project(_)
    | Extend(_) =>
      List.filter_map(
        Part.operands(part),
        ~f=operand => {
          let { head, at, _ }: Definition.seen =
            Definition.look(s, Definition.value(s, operand, env));
          let found =
            switch (at) {
            | Closure({ part, _ }) => [part.typ]
            | Unknown_type(_)
            | Made(_) => []
            };
          Option.some_if(is_of_x(head), found @ [operand.typ]);
        },
      )
    /* No other form needs a tuple or a signature. */
    | _ => []
    };
  (
    List.concat_map(Definition.on_the_way(s, seen), ~f=operands),
    typ_of(s, seen.at),
  );
};
