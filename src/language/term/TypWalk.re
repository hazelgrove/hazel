/* Going through a type. See the interface for the rule and for what follows it. */
module Typ = TermBase.Typ;
module TPat = TermBase.TPat;

type t = Typ.t;

let parts = TermBase.typ_parts;

let map_parts = (~made=?, f: t => t, ty: t): t => {
  let changed = ref(false);
  let f = ty => {
    let ty' = f(ty);
    if (!phys_equal(ty, ty')) {
      changed := true;
    };
    ty';
  };
  let (term, rewrap) = Typ.unwrap_written(ty);
  let term: Typ.term =
    switch (term) {
    | Unknown(Hole(MultiHole([Typ(ty)]))) =>
      Unknown(Hole(MultiHole([Typ(f(ty))])))
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | Deferral
    | TypeMember(_)
    | Var(_) => term
    | Sig(Open(items)) => Sig(Open(List.map(items, ~f=Sig.map_typ(f))))
    | Sig(Closed(items)) =>
      Sig(Closed(ClosedSig.map(Sig.map_typ(f), items)))
    | Parens(ty) => Parens(f(ty))
    | Projector(data, ty) => Projector(data, f(ty))
    | List(ty) => List(f(ty))
    | ProdProjection(ty, label) => ProdProjection(f(ty), label)
    | Path(Select(p, kind, l)) => Path(Select(f(p), kind, l))
    | Path(Literal(a)) => Path(Literal(a))
    | Path(Call(fn, arg)) =>
      let fn = f(fn);
      Path(Call(fn, f(arg)));
    | Path(Instantiate(p, t)) =>
      let p = f(p);
      Path(Instantiate(p, f(t)));
    | Path(Narrow(p, t)) =>
      let p = f(p);
      Path(Narrow(p, f(t)));
    | Path(This) => term
    | Path(Hidden({ name, thing, typ, known })) =>
      let typ = f(typ);
      let known' = Known.map(~made?, ~f=path => Some(f(path)), known);
      /* [made] can have it without asking [f]. */
      if (!phys_equal(known, known')) {
        changed := true;
      };
      Path(
        Hidden({
          name,
          thing,
          typ,
          known: known',
        }),
      );
    | Rec(tp, ty) => Rec(tp, f(ty))
    | Poly(tp, ty) => Poly(tp, f(ty))
    | TypAbs(tp, ty) => TypAbs(tp, f(ty))
    /* In the order of [parts]. */
    | TypParamAp(t1, t2) =>
      let t1 = f(t1);
      TypParamAp(t1, f(t2));
    | ProdExtension(t1, t2) =>
      let t1 = f(t1);
      ProdExtension(t1, f(t2));
    | Arrow(t1, t2) =>
      let t1 = f(t1);
      Arrow(t1, f(t2));
    | TypTuple(tys) => TypTuple(List.map(tys, ~f))
    | Prod(entries) => Prod(TupleEntry.map_types(f, entries))
    | Sum(sm) =>
      Sum(
        List.map(
          sm,
          ~f=
            fun
            | ConstructorMap.Variant(c, ann, ty) =>
              ConstructorMap.Variant(c, ann, Option.map(ty, ~f))
            | BadEntry(ty) => BadEntry(f(ty)),
        ),
      )
    };
  changed^ ? term |> rewrap : ty;
};

/* Paths and arguments can both mention a sibling of a signature.
   Even a disagreement names two paths whose scope can change. */
let in_names_of = (ty: t): list(t) =>
  switch (IdTagged.names(ty)) {
  | Names(names) =>
    List.concat_map(names, ~f=({ name, args }) => [name, ...args])
  | Disagree(paths) => paths
  };

/* How many enclosing signatures the type needs to bind all its
   sibling references. Zero means all are local, -1 that there are
   none (even showing the local names can skip this type). Names
   carried by a signature are outside its binders. */
let member_depth = {
  let table = ObjectTable.create();
  let rec go = (ty: t) =>
    ObjectTable.find_or_add(
      table,
      ty,
      () => {
        let body =
          switch (Typ.written_term(ty)) {
          | TypeMember({ up, _ }) => up + 1
          | Sig(Closed(_)) =>
            let n = deepest(-1, parts(ty));
            n > 0 ? n - 1 : n;
          | _ => deepest(-1, parts(ty))
          };
        deepest(body, in_names_of(ty));
      },
    )
  and deepest = (n, tys) =>
    switch (tys) {
    | [] => n
    | [ty, ...rest] => deepest(Int.max(n, go(ty)), rest)
    };
  go;
};

/* Whether [holds] of [ty] or of a type in it, found once for each type object;
   with [in_names], or in the names and arguments a type was written by. */
let somewhere = (~in_names=false, holds: t => bool): (t => bool) => {
  /* VALID for good: [holds] is asked of the type alone. */
  let table = ObjectTable.create();
  let rec go = ty =>
    ObjectTable.find_or_add(table, ty, () =>
      holds(ty)
      || List.exists(parts(ty), ~f=go)
      || in_names
      && List.exists(in_names_of(ty), ~f=go)
    );
  go;
};

let holds_this = {
  /* VALID for good: it depends on the type alone. */
  let table = ObjectTable.create();
  let rec go = (ty: t) =>
    ObjectTable.find_or_add(table, ty, () =>
      switch (Typ.written_term(ty)) {
      | Path(This) => true
      /* In its entry it is another thing. */
      | Path(Hidden(_)) => false
      | _ => List.exists(parts(ty), ~f=go)
      }
    );
  go;
};

/* Whether a type is just a name, possibly parenthesized or projected. As
   the head of a type application (`f` in `f(Int)`) it names a type
   function, and before a dot (`m` in `m.t`) a module, not a type. */
let rec is_name = (ty: t): bool =>
  switch (Typ.written_term(ty)) {
  | Var(_) => true
  | Parens(t)
  | Projector(_, t) => is_name(t)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | List(_)
  | Arrow(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Sum(_)
  | Prod(_)
  | Deferral
  | Label(_)
  | Rec(_)
  | Poly(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_)
  | TypeMember(_) => false
  };

/* A term binder can affect the meaning of a type through a module
   path even when there are no expressions in the type. */
let has_module_path =
  somewhere((ty: t) =>
    switch (Typ.written_term(ty)) {
    | Path(Select(_, _, _)) => true
    | _ => false
    }
  );

/* The stable expression inside a type. The continuation descends
   through value positions. A type argument or the signature of a
   view is a type in the enclosing context. Before resolution the
   parser still writes each value application as TypParamAp. */
let walk_value_path = (~other, ~written=false, ~in_type=Fn.id, f, path) => {
  /* A repeated argument can be a shared path,
     for example after let b = f(a)(a). */
  let shared = lazy(ObjectTable.create());
  let rec go = (p: t) =>
    switch (Typ.written_term(p)) {
    | Prod(_)
    | Path(Call(_)) =>
      ObjectTable.find_or_add(Lazy.force(shared), p, () => f(below, p))
    | _ => f(below, p)
    }
  and below = (p: t) => {
    let (term, wrap) = Typ.unwrap_written(p);
    let apply = (m, t, make) => {
      let q = go(m);
      let u = in_type(t);
      phys_equal(q, m) && phys_equal(t, u) ? p : wrap(make(q, u));
    };
    switch (term) {
    | Path(Instantiate(m, t)) =>
      apply(m, t, (q, u) => Path(Instantiate(q, u)))
    | Path(Narrow(m, t)) => apply(m, t, (q, u) => Path(Narrow(q, u)))
    | TypParamAp(m, t) when !written =>
      apply(m, t, (q, u) => TypParamAp(q, u))
    | Parens(_)
    | Projector(_)
    | Path(Select(_) | Call(_))
    | ProdProjection(_)
    | Prod(_)
    | TypTuple(_)
    | TypParamAp(_) => map_parts(go, p)
    /* No path children. The caller decides how to read a leaf. */
    | _ => other(p)
    };
  };
  go(path);
};
let map_value_path = walk_value_path(~other=Fn.id);
let map_path_types = (f, p) =>
  map_value_path(~written=true, ~in_type=f, (go, t) => go(t), p);

/* Turn a module path back into the expression it denotes. For checking,
   preserve the source places and report the selections and views. For
   printing, use the spellings of the values and types in scope. */
let as_expression =
    (
      ~dot=Fn.id,
      ~view=Fn.id,
      ~other=Result.fail,
      ~root=TyVar.written,
      ~in_type=Fn.id,
      ~annotation=(p: t) => Grammar.written(p).annotation,
      path,
    ) => {
  let rec go = (p: t): result(TermBase.Exp.t, t) => {
    let wrap = (~at=p, term): TermBase.Exp.t => {
      annotation: annotation(at),
      term,
    };
    let map = (t, f) => Result.map(go(t), ~f=x => wrap(f(x)));
    switch (Typ.written_term(p)) {
    | Var(x) => Ok(wrap(Var(root(x))))
    | Path(Hidden({ name, _ })) => Ok(wrap(Var(root(name))))
    | Path(Literal(a)) => Ok(wrap(Atom(a)))
    | Path(Narrow(m, t)) =>
      let at = view(p);
      Result.map(go(m), ~f=e => wrap(~at, Asc(e, in_type(t))));
    | Parens(p) => map(p, e => Parens(e))
    | Projector(d, p) => map(p, e => Projector(d, e))
    | Path(Select(m, ModuleStep, l)) =>
      let at = dot(p);
      Result.map(go(m), ~f=e => wrap(~at, Dot(e, l)));
    | Prod(es) =>
      List.map(es, ~f=e => go(TupleEntry.value(e)))
      |> Result.all
      |> Result.map(~f=xs => wrap(Tuple(TupleEntry.with_values(es, xs))))
    | Path(Call(f, x)) =>
      Result.bind(go(f), ~f=f => map(x, x => Ap(Forward, f, x)))
    | Path(Instantiate(f, t)) => map(f, f => TypAp(f, in_type(t)))
    /* `F(?).T`: a hole can be a thing, too. */
    | Unknown(Hole(EmptyHole)) => Ok(wrap(EmptyHole))
    /* An invalid token still has a place in the expression. Preserve
       its id so statics marks it and checks the rest of the path. */
    | Unknown(Hole(Invalid(token))) => Ok(wrap(Invalid(token)))
    /* Every other type is no path: only these forms are read as one. */
    | _ => other(p)
    };
  };
  go(path);
};

/* The first free value a client cares about, in source order.
   Asking about a path never descends into its embedded types. */
let find_root = (~f, path) => {
  let found = ref(None);
  ignore(
    map_value_path(
      (go, p) =>
        switch (found^, Typ.written_term(p)) {
        | (Some(_), _) => p
        | (None, Var(x)) =>
          if (f(x)) {
            found := Some(x);
          };
          p;
        | _ => go(p)
        },
      path,
    ),
  );
  found^;
};

let path_types = p => {
  let types = ref([]);
  ignore(
    map_path_types(
      t => {
        types := [t, ...types^];
        t;
      },
      p,
    ),
  );
  List.rev(types^);
};

/* Those of its [parts] whose names are types: not the head of `f(Int)` nor that
   of `m.t`, nor what an unknown type was made of. */
let types_in = (ty: t): list(t) =>
  switch (Typ.written_term(ty)) {
  | TypParamAp(f, arg) when is_name(f) => [arg]
  | Path(Select(m, _, _)) => path_types(m)
  | ProdProjection(m, _) when is_name(m) => []
  | Unknown(_) => []
  /* Each of its lines quantifies its own (ImplicitQuantification). */
  | Sig(_) => []
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Sum(_)
  | Prod(_)
  | Deferral
  | Label(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | Poly(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypeMember(_) => parts(ty)
  };

/* Free variables, each once, of a type and of what is known of a thing. Include arguments of names, or also
   their paths, on request. [types_only] follows types_in. Keep the
   result for each form that can hold a type twice. */
let free_vars_by =
    (
      ~found: (t, TyVar.t) => 'x,
      ~var_of: 'x => TyVar.t,
      ~in_names=false,
      ~in_arguments=false,
      ~types_only=false,
      ~dependencies=false,
      (),
    )
    : (t => list('x), Known.t => list('x)) => {
  /* VALID for good: by name, whatever the names mean around the type. */
  let table = ObjectTable.create();
  let named = ObjectTable.create();
  let in_known = ObjectTable.create();
  /* Before name resolution M and the root of M.T can have the same
     spelling. Keep the namespace until all binders have been removed. */
  let without = (~root=false, names, xs) =>
    List.filter(xs, ~f=((value, x)) =>
      !Bool.equal(root, value)
      || !List.mem(names, var_of(x), ~equal=TyVar.equal)
    );
  let union = (xs, ys) =>
    List.is_empty(ys)
      ? xs
      : xs
        @ List.filter(ys, ~f=((value, y)) =>
            !
              List.exists(xs, ~f=((root, x)) =>
                Bool.equal(root, value)
                && TyVar.equal(var_of(x), var_of(y))
              )
          );
  let rec of_parts = (ty: t): list((bool, 'x)) =>
    switch (Typ.written_term(ty)) {
    /* The root in M.T denotes a value. The arguments of a family
       and the declarations of a nested signature can depend on types. */
    | Path(Select(m, _, _)) when dependencies => of_types(path_types(m))
    | Path(Select(m, _, _)) when !types_only =>
      ObjectTable.find_or_add(table, ty, () => of_path(m))
    /* All other nodes delegate to the shared traversal, which determines their children. */
    | _ => of_types(types_only ? types_in(ty) : parts(ty))
    }
  and of_path = m => {
    let uses = ref([]);
    let add = ty => {
      uses := [free(ty), ...uses^];
      ty;
    };
    let leaf = (p: t) => {
      let xs =
        switch (Typ.written_term(p)) {
        | Var(x) => [(true, found(p, x))]
        /* Only variables denote roots. Any embedded type keeps its own binders. */
        | _ => free_in_term(p)
        };
      uses := [xs, ...uses^];
      p;
    };
    ignore(
      walk_value_path(
        ~written=true,
        ~in_type=add,
        ~other=leaf,
        (go, p) => {
          let p = go(p);
          if (in_names || in_arguments) {
            List.iter(inputs(p), ~f=ty => ignore(add(ty)));
          };
          p;
        },
        m,
      ),
    );
    together(List.rev(uses^));
  }
  and of_types = tys => together(List.map(tys, ~f=free))
  and together = lists =>
    switch (lists |> List.filter(~f=xs => !List.is_empty(xs))) {
    | [] => []
    | [xs] => xs
    | several =>
      let types = Hash_set.create((module TyVar));
      let roots = lazy(Hash_set.create((module TyVar)));
      List.concat_map(
        several,
        ~f=
          List.filter(~f=((root, x)) => {
            let seen = root ? Lazy.force(roots) : types;
            let is_new = !Hash_set.mem(seen, var_of(x));
            Hash_set.add(seen, var_of(x));
            is_new;
          }),
      );
    }
  and inputs = ty =>
    in_names
      ? in_names_of(ty)
      : List.concat_map(IdTagged.called(ty), ~f=({ args, _ }) => args)
  and free = (ty: t): list((bool, 'x)) =>
    switch (IdTagged.names(ty)) {
    | Names([_, ..._])
    | Disagree(_) when in_names || in_arguments =>
      ObjectTable.find_or_add(named, ty, () => {
        List.fold(inputs(ty), ~init=free_in_term(ty), ~f=(xs, arg) =>
          union(xs, free(arg))
        )
      })
    | _ => free_in_term(ty)
    }
  and free_in_term = (ty: t): list((bool, 'x)) =>
    switch (Typ.written_term(ty)) {
    | Var(x) => [(false, found(ty, x))]
    | Rec(tp, _)
    | Poly(tp, _)
    | TypAbs(tp, _) =>
      ObjectTable.find_or_add(table, ty, () =>
        without(TPat.tyvars_of(tp), of_parts(ty))
      )
    | Prod(_)
    | Sum(_)
    | Arrow(_)
    | TypParamAp(_)
    | TypTuple(_)
    | Sig(Closed(_))
    /* The function and argument may share a long prefix through
       second names, as in let y = f(x)(x). */
    | Path(Call(_))
    | ProdExtension(_)
    /* An argument that grows is a long chain of these. */
    | List(_) => ObjectTable.find_or_add(table, ty, () => of_parts(ty))
    | Path(Hidden({ typ, known, _ })) =>
      ObjectTable.find_or_add(table, ty, () =>
        union(free(typ), of_known(known))
      )
    | Sig(Open(items)) when !types_only =>
      ObjectTable.find_or_add(table, ty, () => of_items(items))
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Deferral
    | Label(_)
    | Parens(_)
    | Projector(_)
    | Path(_)
    | ProdProjection(_)
    | Sig(Open(_))
    | TypeMember(_) => of_parts(ty)
    }
  /* What is known of a module is in what is known of each that holds it. */
  and of_known = ({ at, parts }: Known.t): list((bool, 'x)) => {
    let of_parts = ks =>
      ObjectTable.find_or_add(in_known, parts, () =>
        List.fold(Lazy.force(ks), ~init=[], ~f=(xs, k) =>
          union(xs, of_known(k))
        )
      );
    union(
      of_types(Option.to_list(at)),
      switch (parts) {
      | Nothing => []
      | Entries(ks) => of_parts(lazy(ks))
      | Members(ks) => of_parts(lazy(List.map(ks, ~f=snd)))
      | Result(k)
      | Elements(k) => of_parts(lazy([k]))
      },
    );
  }
  and of_items = (items: list(Sig.t)): list((bool, 'x)) => {
    let declarations = Sig.declarations(items);
    let types =
      List.concat_map(declarations, ~f=((item, declares)) =>
        switch (declares) {
        | Some((label, name)) when Sig.declares_type(item) => [
            TyVar.of_written(label),
            name,
          ]
        | Some(_)
        | None => []
        }
      );
    List.fold_right(
      declarations,
      ~init=[],
      ~f=((item, declares), after) => {
        let names =
          switch (declares) {
          | Some(_) when dependencies && !Sig.declares_type(item) => []
          | Some((written, bound)) => [TyVar.of_written(written), bound]
          | None => []
          };
        let in_type =
          switch (item.term) {
          | SigType(tp, def) =>
            let params =
              switch (TPat.alias_head(tp)) {
              | Some((_, _, params)) =>
                List.concat_map(params, ~f=TPat.tyvars_of)
              | None => []
              };
            Option.exists(def, ~f=TPat.in_previous_scope(tp))
              ? params : types @ params;
          | SigLet(_)
          | SigModule(_)
          | SigHole(_)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) => []
          };
        let own = of_types(Option.to_list(Sig.typ_of_item(item)));
        union(
          without(in_type, own),
          without(~root=!Sig.declares_type(item), names, after),
        );
      },
    );
  };
  let names = uses => {
    let xs = List.map(uses, ~f=snd);
    List.exists(uses, ~f=fst)
      ? List.stable_dedup(xs, ~compare=(x, y) =>
          TyVar.compare(var_of(x), var_of(y))
        )
      : xs;
  };
  (ty => names(free(ty)), k => names(of_known(k)));
};
let (first_uses, _) =
  free_vars_by(
    ~found=(ty, x) => (x, ty),
    ~var_of=fst,
    ~types_only=true,
    (),
  );
let names_by = free_vars_by(~found=(_, x) => x, ~var_of=Fn.id);
let (free_vars_in_all, _) = names_by();
let (type_dependencies, _) = names_by(~dependencies=true, ());
let (free_vars_in_types, _) = names_by(~types_only=true, ());
let unbound = (~bound: list(TyVar.t), free: list(TyVar.t)): list(TyVar.t) =>
  List.is_empty(bound)
    ? free
    : List.filter(free, ~f=x => !List.mem(bound, x, ~equal=TyVar.equal));
let free_vars = (~bound=[], ~types_only=false, ty: t): list(TyVar.t) =>
  unbound(
    ~bound,
    types_only ? free_vars_in_types(ty) : free_vars_in_all(ty),
  );
let free_vars_of_ended = (entry): list(TyVar.t) =>
  free_vars_in_all(
    Grammar.typ({
      term: Path(Hidden(entry)),
      annotation: IdTagged.IdTag.temp(),
    }),
  );
let (substitution_vars, _) = names_by(~in_arguments=true, ());
let (mentioned_vars_in_all, mentioned_vars_in_known) =
  names_by(~in_names=true, ());
let mentioned_vars_in_parts = parts =>
  mentioned_vars_in_known({
    at: None,
    parts,
  });
let mentioned_vars = (~bound=[], ty: t): list(TyVar.t) =>
  unbound(~bound, mentioned_vars_in_all(ty));

type hidden = Grammar.hidden(IdTagged.IdTag.t);
let hidden_in: t => list(hidden) = {
  /* VALID for good: they are written in the type. */
  let table = ObjectTable.create();
  let rec go = (ty: t) =>
    switch (Typ.written_term(ty)) {
    | Path(Hidden(it)) => [it]
    | Atom(_)
    | Var(_)
    | TypeMember(_) => []
    | _ =>
      ObjectTable.find_or_add(table, ty, () =>
        List.fold(parts(ty), ~init=[], ~f=(found, part) =>
          union(found, go(part))
        )
      )
    }
  and union = (xs, ys) =>
    xs
    @ List.filter(ys, ~f=(y: hidden) =>
        !List.exists(xs, ~f=(x: hidden) => TyVar.equal(x.name, y.name))
      );
  go;
};
let with_entries = (all: list(hidden)): list(hidden) => {
  let rec go = (found, next: list(hidden)) =>
    switch (next) {
    | [] => List.rev(found)
    | [it, ...rest]
        when
          List.exists(found, ~f=(x: hidden) => TyVar.equal(x.name, it.name)) =>
      go(found, rest)
    | [it, ...rest] =>
      let named =
        List.concat_map([it.typ, ...Known.paths(it.known)], ~f=hidden_in);
      go([it, ...found], named @ rest);
    };
  go([], all);
};

/* Most types are small, and are gone through in less than it takes to keep
   anything. */
let steps_to_keep = 50;
type visits('a) = {
  steps: ref(int),
  steps_to_keep: int,
  /* The variables bound since [around]. */
  names: list(TyVar.t),
  around: option(visits('a)),
  found: ObjectTable.t(t, 'a),
};
let visits_keeping = (~after: int): visits('a) => {
  steps: ref(0),
  steps_to_keep: after,
  names: [],
  around: None,
  found: ObjectTable.create(),
};
let beside = (visits: visits('a)): visits('a) => {
  steps: visits.steps,
  steps_to_keep: visits.steps_to_keep,
  names: [],
  around: None,
  found: ObjectTable.create(),
};
let visits = (): visits('a) => visits_keeping(~after=steps_to_keep);
let under = (names: list(TyVar.t), visits: visits('a)): visits('a) => {
  steps: visits.steps,
  steps_to_keep: visits.steps_to_keep,
  names,
  around: Some(visits),
  found: ObjectTable.create(),
};
let work = ref(0);

/* One more step, and whether there were so many that it pays to keep things. */
let is_long = (visits: visits('a)): bool => {
  incr(visits.steps);
  incr(work);
  visits.steps^ > visits.steps_to_keep;
};
let rec table_for =
        (tys: list(t), visits: visits('a)): ObjectTable.t(t, 'a) =>
  switch (visits.around) {
  | Some(around)
      when
        !
          List.exists(tys, ~f=ty =>
            List.exists(
              mentioned_vars(ty),
              ~f=List.mem(visits.names, ~equal=TyVar.equal),
            )
          ) =>
    table_for(tys, around)
  | Some(_)
  | None => visits.found
  };
/* What has ended is kept from the first step on: it holds all that is known of it,
   and has to stay one object in each type that it is in. */
let is_ended = (ty: t) =>
  switch (Typ.written_term(ty)) {
  | Path(Hidden(_)) => true
  /* The rest holds no more than what is written there. */
  | _ => false
  };
let visit = (visits: visits('a), ty: t, find: unit => 'a): 'a =>
  is_long(visits) || is_ended(ty)
    ? ObjectTable.find_or_add(table_for([ty], visits), ty, find) : find();

let visit_pair =
    (visits: visits(list((t, 'a))), ty: t, beside: t, find: unit => 'a): 'a =>
  if (is_long(visits)) {
    let table = table_for([ty, beside], visits);
    let with_ty = Option.value(ObjectTable.find(table, ty), ~default=[]);
    switch (List.Assoc.find(with_ty, beside, ~equal=phys_equal)) {
    | Some(found) => found
    | None =>
      let found = find();
      ObjectTable.set(table, ty, [(beside, found), ...with_ty]);
      found;
    };
  } else {
    find();
  };

let once_by = (visits: visits(t), f: (t => t, t) => t): ((t => t, t) => t) =>
  (continue, ty) => visit(visits, ty, () => f(continue, ty));
let once = f => once_by(visits(), f);
let once_in_term = f => once_by(visits_keeping(~after=0), f);

let map_roots = (f: t => t) => {
  let visits = visits();
  let rec go = (path: t) =>
    visit(visits, path, () =>
      switch (Typ.written_term(path)) {
      | Var(_)
      | Path(This | Hidden(_)) => f(path)
      | _ => map_parts(go, path)
      }
    );
  go;
};
let each = (~before_entry=?, f: t => unit, ty: t): unit => {
  let visits = visits();
  let rec go = ty =>
    visit(
      visits,
      ty,
      () => {
        f(ty);
        switch (Grammar.written(ty).term, before_entry) {
        | (Prod(entries), Some(before)) =>
          List.iter(
            entries,
            ~f=entry => {
              before(entry);
              go(TupleEntry.value(entry));
            },
          )
        /* Only a product interleaves labels with its children. */
        | _ => List.iter(parts(ty), ~f=go)
        };
      },
    );
  go(ty);
};
