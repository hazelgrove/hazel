type t = {
  written: TyVar.t,
  name: TyVar.t,
  binder: TPat.t,
  params: list(TPat.t),
  def: Typ.t,
  kind: TypKind.t,
  meaning: Typ.alias_def,
  is_contractive: bool,
  needs_entries_of_itself: Lazy.t(list(list(Typ.t))),
  typ: Typ.t,
  inside: Typ.t,
  /* The scope on this line, including any needed forward references. */
  peers: Ctx.t,
  /* The scope in which typ is closed, shared by forward declarations. */
  at: Ctx.t,
  /* With the other names still in scope, for the public signature. */
  equation: Typ.t,
  circle: bool,
  previous: bool,
  reexport: bool,
};

let bind = (~kind as binding=?, ctx: Ctx.t, decl: t): Ctx.t =>
  Typ.bind_named(
    ctx,
    ~name=decl.name,
    ~typ_kind=decl.kind,
    decl.binder,
    Option.value(binding, ~default=Ctx.Singleton(decl.typ)),
  );

let bind_params = (ctx, params) =>
  Typ.bind_binders(~skip_base=true, ctx, params);

let bind_in_def = (decl: t): Ctx.t => {
  let ctx = decl.peers;
  bind_params(
    decl.previous
      ? Ctx.at_type_item(ctx, TyVar.written(decl.name))
      : (
        switch (decl.meaning) {
        /* Erasing a bad application can remove the only reference to self.
           The written callee still needs the alias to explain that error. */
        | Plain
            when
              !
                List.mem(
                  Typ.free_vars(decl.def),
                  decl.name,
                  ~equal=TyVar.equal,
                ) =>
          bind(~kind=Abstract, ctx, decl)
        | Plain
        | Recursive(_) => bind(~kind=Singleton(decl.inside), ctx, decl)
        }
      ),
    decl.params,
  );
};
type sig_item_closed =
  | Item(Sig.t)
  | Duplicate(Sig.member)
  | NotAName
  | BaseType;

/* The operands in [body] of an `..l` or an extension that ask for the head of
   [name], while it is still abstract: only a demand for its own entries blocks a
   definition. In particular, (a=A.b) already has a shape, while (a=A.b).a needs
   A. A type function has the shape of its body: `type A = abs q -> A(q).b` is
   `type A(q) = A(q).b`. */
let needs_entries_of_itself = (ctx, name, body) => {
  let rec go = (ctx, ty) => {
    let (operands, head) = Typ.operands_of_variable(ctx, name, ty);
    switch (Typ.written_term(head)) {
    | TypAbs(params, body) =>
      let (ctx, _, body) = Typ.under_binder(ctx, params, body);
      operands @ go(ctx, body);
    /* Any other head is a shape. */
    | _ => operands
    };
  };
  go(ctx, body);
};

type sig_item_scope = {
  written: Sig.t,
  closed: sig_item_closed,
  /* The member as [ctx] reads it: the members before it are bound there by
     name, where the closed item says where they are. */
  member: option(Sig.member),
  decl: option(t),
  ctx: Ctx.t,
};

/* The pattern as written can have several annotations. Statics checks
   each, but only the outermost declares the member. Keep that declaration
   in the closed type so it has no other, unscoped types in the pattern. */
let declaration = (item: Sig.t): Sig.t => {
  let rec bare = (mp: MPat.t): MPat.t =>
    switch (mp.term) {
    | Asc(inner, _) => bare(inner)
    | _ => mp
    };
  switch (item.term) {
  | SigLet(p) =>
    let pat = Pat.strip_wrappers(p);
    switch (pat.term) {
    | Asc(inner, ty) =>
      switch (Pat.strip_wrappers(inner).term) {
      | Asc(_) => {
          ...item,
          term:
            SigLet({
              ...pat,
              term: Asc(Pat.unannotated(inner), ty),
            }),
        }
      | _ => item
      }
    | _ => item
    };
  | SigModule({ term: Asc({ term: Asc(_), _ } as inner, ty), _ } as mp) => {
      ...item,
      term:
        SigModule({
          ...mp,
          term: Asc(bare(inner), ty),
        }),
    }
  | _ => item
  };
};

let closed_of_scopes = (scopes: list(sig_item_scope)): ClosedSig.t(Sig.t) =>
  scopes
  |> List.filter_map(~f=(scope: sig_item_scope) =>
       switch (scope.closed) {
       | Item(item) => Some(item)
       | Duplicate(_)
       | NotAName
       | BaseType => None
       }
     )
  |> ClosedSig.of_items;

/* A filling can name an in-scope type parameter. Carry its argument
   through substitution and comparison. Exclude the alias being defined. */
let close_hole = (~own, ctx: Ctx.t, item: Sig.t) => {
  let hole = pieces => {
    let args =
      List.filter_map(
        ctx.entries,
        ~f=
          fun
          | TVarEntry({ name, kind: Abstract, _ })
              when
                !List.mem(own, name, ~equal=TyVar.equal)
                && Option.exists(
                     Ctx.lookup_tvar_as_written(ctx, TyVar.written(name)),
                     ~f=TyVar.equal(name),
                   ) =>
            Some(Typ.temp(Var(name)))
          | _ => None,
      );
    switch (args) {
    | [] => item
    | [_, ..._] => {
        ...item,
        term: SigHole(pieces, Typ.temp(TypTuple(args))),
      }
    };
  };
  switch (item.term) {
  | EmptyHole => hole([])
  | MultiHole(xs) => hole(xs)
  | _ => item
  };
};

/* One kind cache per closing. */
type closing = {mutable kinds: Id.Map.t((IdTagged.IdTag.t, TypKind.t))};
let closing = () => { kinds: Id.Map.empty };

/* The kind of a signature is Type without looking at its items. Get
   the binder's kind first so each nested definition can be closed with
   it in scope. Closing the body to find its kind and then again to
   check its self references would double the work at every binder. */
let close_recursive =
    (~scope, ~binder, ~names, ~kind_of, ~bind, ~read, def: Typ.t) => {
  let at = kind => {
    let ctx = bind(kind);
    (kind, ctx, read(ctx));
  };
  switch (kind_of(def)) {
  | kind => at(kind)
  /* Only a demand for the contents of an open signature, for instance
     by a projection, forces Kinding's lazy type. */
  | exception Sig.OpenSignature =>
    /* If this definition needs no enclosing name, a second reading of
       an enclosing projection cannot change its kind. Remember just the
       kind at this occurrence. Each reading still binds its own names
       and closes its holes in its own scope. */
    let independent =
      !IdTagged.is_temp(binder)
      && List.is_empty(Typ.free_vars(~bound=names, def));
    let id = TPat.rep_id(binder);
    switch (Id.Map.find(scope.kinds, id)) {
    | Some((annotation, kind))
        when
          independent
          && phys_equal(annotation, Grammar.written(def).annotation) =>
      at(kind)
    | _ =>
      let first = read(bind(TypKind.Unknown));
      let kind = kind_of(first);
      if (independent) {
        scope.kinds =
          Id.Map.set(
            scope.kinds,
            ~key=id,
            ~data=(Grammar.written(def).annotation, kind),
          );
      };
      TypKind.equal(kind, Unknown)
      || !
           List.exists(names, ~f=name =>
             List.mem(Typ.free_vars(first), name, ~equal=TyVar.equal)
           )
        ? (kind, bind(kind), first) : at(kind);
    };
  };
};

/* Tuple labels and integers in a path use the parameter type, as in
   an expression. Wait for closing so the maker can be an earlier
   member of this signature. Name resolution only binds its site. */
let needs_closing =
  TypWalk.somewhere(t =>
    switch (Typ.written_term(t)) {
    | Sig(Open(_))
    | Path(Call(_))
    | Path(Literal(Int(_))) => true
    | _ => false
    }
  );
let rec argument = (ctx: Ctx.t, input, x) => {
  let (term, wrap) = Typ.unwrap_written(x);
  switch (term) {
  | Parens(a) => wrap(Parens(argument(ctx, input, a)))
  | Projector(d, a) => wrap(Projector(d, argument(ctx, input, a)))
  | _ =>
    let lift =
      switch (
        LabeledTupleStaticsHelpers.sole_labeled_field(ctx, input),
        term,
      ) {
      | (Some((field, name, ty)), _) =>
        let supplied =
          switch (term) {
          | Prod(es) => Some(es)
          | Path(Literal(_)) => Some([])
          | _ =>
            Typ.path_value_type(ctx, x)
            |> Option.bind(~f=t =>
                 switch (Typ.tuple_type(ctx, t)) {
                 | Entries(es) => Some(es)
                 | NoTuple => Some([])
                 | MayBeTuple => None
                 }
               )
          };
        switch (supplied) {
        | Some([entry])
            when
              TupleEntry.may_line_up(
                Typ.label_claim(field),
                TupleEntry.term_claim(entry),
              ) =>
          None
        | Some(_) => Some((name, ty))
        | None => None
        };
      | _ => None
      };
    switch (lift) {
    | Some((name, ty)) =>
      Typ.temp(Prod([TupleEntry.labeled(name, argument(ctx, ty, x))]))
    | None =>
      switch (term) {
      | Prod(es) =>
        let (es, tys) =
          MatchedTyp.prod(ctx, es, TupleEntry.term_claim, input);
        wrap(
          Prod(
            List.map2_exn(
              es,
              tys,
              ~f=(e, ty) => {
                let e =
                  TupleEntry.map(argument(ctx, TupleEntry.value(ty)), e);
                Option.value_map(
                  TupleEntry.known_label_name(ty), ~default=e, ~f=l =>
                  TupleEntry.with_inferred_label(l, e)
                );
              },
            ),
          ),
        );
      | Path(Literal(Int(_) as a)) when Option.is_some(ctx.use_mode) =>
        let ana = MatchedTyp.atom(ctx, input);
        switch (Operators.replace_literal(a, ana, ctx.use_mode)) {
        | Ok(value) => wrap(Path(Literal(value)))
        /* The expression judgement reports an unrepresentable integer. */
        | Error(_) => x
        };
      | _ => x
      }
    };
  };
};

/* Only a type line looks ahead. A value (also a module) is still read once
   we reach it. Use binder sites here, since a later equation can mention a
   different T from the one in scope at the first equation. */
type line = {
  tp: TPat.t,
  head: TPat.t,
  name: TyVar.t,
  body: Typ.t,
  uses: list(TyVar.t),
};

let line = ((tp, body)) =>
  TPat.alias_head(tp)
  |> Option.bind(~f=((written, head, params)) =>
       Ctx.is_base_typ(written)
         ? None
         : Some({
             tp,
             head,
             body,
             name: TyVar.named_at(written, TPat.rep_id(head)),
             uses: {
               let bound = List.concat_map(params, ~f=TPat.tyvars_of);
               List.filter(TypWalk.type_dependencies(body), ~f=x =>
                 !List.mem(bound, x, ~equal=TyVar.equal)
               );
             },
           })
     );

let dependencies = lines => {
  let add = (names, i, { name, _ }: line) =>
    Ctx.TyVarMap.set(names, ~key=name, ~data=i)
    |> Ctx.TyVarMap.set(~key=TyVar.of_written(TyVar.written(name)), ~data=i);
  let after =
    Array.foldi(
      lines,
      ~init=Ctx.TyVarMap.empty,
      ~f=(i, names, _) => {
        let j = Array.length(lines) - i - 1;
        add(names, j, lines[j]);
      },
    );
  let before = ref(Ctx.TyVarMap.empty);
  Array.mapi(
    lines,
    ~f=(i, item) => {
      let previous = TPat.in_previous_scope(item.tp, item.body);
      let local = previous ? before^ : add(before^, i, item);
      before := add(before^, i, item);
      List.filter_map(item.uses, ~f=x =>
        switch (Ctx.TyVarMap.find(local, x)) {
        | Some(j) => Option.some_if(i != j, j)
        | None => previous ? None : Ctx.TyVarMap.find(after, x)
        }
      );
    },
  );
};

/* Give each type a projection of the same closed signature. Part already
   gives sibling references lazy definitions, including at new arguments.
   Use private labels when two equations bind the same name. */
let group_signature = (decls: list(t)) => {
  let labels = List.map(decls, ~f=d => TyVar.written(d.name));
  let labels =
    List.contains_dup(labels, ~compare=String.compare)
      ? List.mapi(labels, ~f=(i, _) => "T" ++ Int.to_string(i)) : labels;
  let siblings =
    List.fold2_exn(
      decls, labels, ~init=Ctx.TyVarMap.empty, ~f=(acc, d, label) =>
      Ctx.TyVarMap.set(acc, ~key=d.name, ~data=Grammar.TypeRoot(label))
    );
  let refer = Typ.to_member_refs(~siblings);
  let items =
    List.zip_exn(labels, decls)
    |> List.sort(~compare=((a, _), (b, _)) => String.compare(a, b))
    |> List.map(~f=((label, d)) =>
         Sig.type_item(~id=TPat.rep_id(d.binder), label, refer(d.typ))
       );
  (labels, Typ.temp(Sig(Closed(ClosedSig.of_items(items)))));
};

/* A head cycle belongs to the definitions on the cycle. The same
   Part can be reached from several labels, so report it just once. */
let together = (ctx, decls) => {
  let (labels, signature) = group_signature(decls);
  let scope = Definition.scope(ctx);
  let seen = Hash_set.create((module Int));
  let nonrec_line = List.find(decls, ~f=d => d.previous);
  let project = (signature, label) => {
    let typ =
      Typ.temp(ProdProjection(signature, Label.temp(Label(label))));
    (typ, Definition.of_typ(scope, typ));
  };
  let check = (d, label) => {
    let bad = circle => {
      let typ = Typ.type_function(d.params, Typ.temp(Unknown(Internal)));
      (
        {
          ...d,
          typ,
          inside: typ,
          equation: typ,
          circle,
        },
        None,
      );
    };
    switch (nonrec_line) {
    | Some(first) => bad(phys_equal(first, d))
    | None =>
      let (typ, value) = project(signature, label);
      switch (Definition.head_circle(scope, value)) {
      | [] => (d, Some((typ, value)))
      | [_, ..._] as cycle =>
        let marked =
          List.exists(cycle, ~f=(p: Part.t) => Hash_set.mem(seen, p.id));
        List.iter(cycle, ~f=(p: Part.t) => Hash_set.add(seen, p.id));
        bad(!marked);
      };
    };
  };
  let checked = List.map2_exn(decls, labels, ~f=check);
  /* B=(x=A,y=Int) has a head even when A=B..x does not. Recover A
     inside B too, or checking the projection reports the circle again. */
  let recovered = lazy(snd(group_signature(List.map(checked, ~f=fst))));
  List.map2_exn(checked, labels, ~f=((d, result), label) =>
    switch (result) {
    | None => d
    | Some(original) =>
      let (typ, value) =
        Hash_set.is_empty(seen)
          ? original : project(Lazy.force(recovered), label);
      {
        /* Only now can an alias have the kind of a later family. */
        ...d,
        kind: Definition.kind(scope, value),
        typ,
        inside: typ,
      };
    }
  );
};

type reader = (Ctx.t, TPat.t, Typ.t) => option(t);

/* Read a dependency at most once, when a line first asks for it. Already
   bound declarations stay in the ordinary scope, including any recovery
   from the signature that the module is checked against. */
let reader = (~read, ~prepare, lines, deps, ~paths, ~record): reader => {
  let count = Array.length(lines);
  let done_ = Array.create(~len=count, None);
  let by_site =
    Array.foldi(lines, ~init=Ctx.TyVarMap.empty, ~f=(i, m, l) =>
      Ctx.TyVarMap.set(m, ~key=l.name, ~data=i)
    );
  let next = (ctx, i) => {
    let through =
      List.concat_map(paths[i], ~f=(v: Ctx.var_entry) =>
        List.filter_map(Typ.free_vars(v.typ), ~f=Ctx.TyVarMap.find(by_site))
      );
    List.filter(deps[i] @ through, ~f=j =>
      Option.is_none(Ctx.lookup_tvar(ctx, lines[j].name))
    );
  };
  let at = (ctx, i) =>
    List.fold(paths[i], ~init=ctx, ~f=(ctx, v: Ctx.var_entry) =>
      Option.is_some(Ctx.lookup_var_named(ctx, v.name))
        ? ctx : Ctx.extend(ctx, VarEntry(v))
    );
  let peers = (ctx, i, js) =>
    List.fold(js, ~init=at(ctx, i), ~f=(ctx, j) =>
      switch (done_[j]) {
      | Some(d) => bind(ctx, d)
      | None =>
        Typ.bind_named(
          ctx,
          ~name=lines[j].name,
          ~typ_kind=Unknown,
          lines[j].head,
          Abstract,
        )
      }
    );
  /* References outside this component are ready. Those in the
     component stay abstract until all its equations have been read. */
  let finish = (ctx, group) => {
    let one = i => {
      let { tp, body, _ } = lines[i];
      let js = next(ctx, i);
      let inner = peers(ctx, i, js);
      /* Like self, an unfinished peer can have entries. Kinding must
         keep selections from it until we close the equations. */
      let pending =
        List.filter_map(js, ~f=j =>
          Option.some_if(Option.is_none(done_[j]), lines[j].name)
        );
      let d = Option.value_exn(read(~pending, inner, tp, body));
      let keep = name =>
        Option.exists(Ctx.TyVarMap.find(by_site, name), ~f=j =>
          Option.is_none(done_[j])
        );
      let typ =
        phys_equal(inner, ctx)
          ? d.typ : Typ.leave_scope(~keep, ~inner, ~outer=ctx, ()).typ(d.typ);
      {
        ...d,
        typ,
        at: ctx,
      };
    };
    let ds = List.map(group, ~f=one);
    let ds = List.length(ds) > 1 ? together(ctx, ds) : ds;
    List.iter2_exn(group, ds, ~f=(j, d) => done_[j] = Some(d));
  };
  let resolve = (ctx, i) => {
    if (Option.is_none(done_[i])) {
      Question.groups([i], ~next=j =>
        List.filter(next(ctx, j), ~f=k => Option.is_none(done_[k]))
      )
      |> List.iter(~f=finish(ctx));
    };
    let d = Option.value_exn(done_[i]);
    let earlier = d.at;
    if (!phys_equal(ctx, earlier) && TypWalk.has_module_path(lines[i].body)) {
      /* The value now has its site. A type with the same spelling
         must not add an edge through that value. */
      let resolved = Typ.resolve_vars(ctx, lines[i].body);
      /* A manifest member of q can itself name p.T. Walk back from
         this line so each required value brings its own roots into scope.
         Replaying the entries oldest first also preserves shadowing. */
      let need = (names, ty) =>
        List.fold(Typ.free_vars(ty), ~init=names, ~f=(names, key) =>
          Ctx.TyVarMap.set(names, ~key, ~data=())
        );
      let (_, values) =
        List.fold(
          List.take(ctx.entries, ctx.size - earlier.size),
          ~init=(need(Ctx.TyVarMap.empty, resolved), []),
          ~f=((names, values) as acc, entry) =>
          switch ((entry: Ctx.entry)) {
          | VarEntry(v) when Ctx.TyVarMap.mem(names, v.name) => (
              need(names, v.typ),
              [v, ...values],
            )
          | VarEntry(_)
          | ConstructorEntry(_)
          | TVarEntry(_)
          | TheoremEntry(_)
          | LivelitEntry(_) => acc
          }
        );
      record(i, values);
    };
    /* By this line all preceding values are in scope as well. */
    let here =
      prepare(peers(ctx, i, next(ctx, i)), lines[i].tp, lines[i].body);
    Some({
      ...d,
      peers: here,
    });
  };
  (ctx, tp, def) =>
    switch (TPat.alias_head(tp)) {
    | Some((x, head, _)) =>
      switch (
        Ctx.TyVarMap.find(by_site, TyVar.named_at(x, TPat.rep_id(head)))
      ) {
      | Some(i) => resolve(ctx, i)
      | None => read(~pending=[], ctx, tp, def)
      }
    | None => read(~pending=[], ctx, tp, def)
    };
};

/* Only forward references across values used as paths need a retry.
   A later equation can refine the type of an earlier value. One pass
   propagates that information across at least one more forward lookup.
   After as many retries as there are such edges, a longer chain must
   revisit an edge. Stop there: feeding p.T back through the inferred type
   of p can otherwise add a list around the same hole on every pass. */
let with_lines = (~read, ~prepare=(ctx, _, _) => ctx, ctx, defs, f) => {
  let read = (~pending, ctx, tp, def) =>
    read(~pending, prepare(ctx, tp, def), tp, def);
  let lines = Array.of_list(List.filter_map(defs, ~f=line));
  let ctx =
    Ctx.with_type_items(
      ctx,
      Array.to_list(lines) |> List.map(~f=l => TyVar.written(l.name)),
    );
  let deps = dependencies(lines);
  if (!Array.existsi(deps, ~f=(i, js) => List.exists(js, ~f=j => j > i))) {
    f(~forward=false, ctx, read(~pending=[]));
  } else {
    let paths = Array.create(~len=Array.length(lines), []);
    let rec pass = retries => {
      let changed = ref(false);
      let record = (i, values) => {
        let same = (p: Ctx.var_entry, v: Ctx.var_entry) =>
          TyVar.equal(p.name, v.name) && Typ.equal(p.typ, v.typ);
        if (!List.equal(same, paths[i], values)) {
          paths[i] = values;
          changed := true;
        };
      };
      let result =
        f(
          ~forward=true,
          ctx,
          reader(~read, ~prepare, lines, deps, ~paths, ~record),
        );
      let edges =
        Array.fold(paths, ~init=0, ~f=(n, vs) => n + List.length(vs));
      changed^ && retries < edges ? pass(retries + 1) : result;
    };
    pass(0);
  };
};

/* While a recursive definition is being closed its name is abstract,
   like a parameter. Unlike a parameter it can have entries. Carry these
   names through a signature, including into each member's definition,
   until the complete definition is available to Kinding. */
let rec resolve_in =
        (~scope, ~own, ctx: Ctx.t, tpat: TPat.t, def: Typ.t): option(t) =>
  TPat.alias_head(tpat)
  |> Option.map(~f=((written, head, params)) => {
       /* The definition may refer to the alias itself and to the head's
          parameters. Both are bound before the definition is resolved, so
          that it names them, and not outer types of their names. */
       let (ctx_self, name, binder) =
         Typ.bind_tvar(
           ctx,
           ~name=written,
           ~typ_kind=TypKind.Unknown,
           head,
           Abstract,
         );
       let previous = TPat.in_previous_scope(tpat, def);
       let (ctx_def, rev_params) =
         List.fold_left(
           params,
           ~init=(previous ? ctx : ctx_self, []),
           ~f=((ctx, acc), p) => {
             let (ctx, p) =
               Typ.bind_tpat_abstract(~site=true, ~skip_base=true, ctx, p);
             (ctx, [p, ...acc]);
           },
         );
       let params = List.rev(rev_params);
       let def = ImplicitQuantification.resolve_written(ctx_def, def);
       /* What a line of a signature quantifies is that line's own binder by now,
          and no name that closing could mean by another. */
       let kind_of = ty => {
         let k = Kinding.kind_of_typ(ctx_def, ty);
         switch (params) {
         | [] => k
         | [_, ..._] =>
           TypKind.arrows(List.map(params, ~f=_ => TypKind.Type), k)
         };
       };
       let (kind, ctx_def, closed) =
         close_recursive(
           ~scope,
           ~binder,
           ~names=[name],
           ~kind_of,
           ~bind=
             typ_kind =>
               bind_params(
                 previous
                   ? ctx
                   : Typ.bind_named(ctx, ~name, ~typ_kind, binder, Abstract),
                 params,
               ),
           ~read=ctx => close_in(~scope, ~own=[name, ...own], ctx, def),
           def,
         );
       let (inside, body, is_contractive) =
         Kinding.recursive_body(~own, ctx_def, binder, params, kind, closed);
       let typ_fun = Typ.type_function(params, body);
       let meaning = Typ.recursive_def(binder, typ_fun);
       let (typ, needs_entries_of_itself) =
         switch (meaning) {
         | Plain => (typ_fun, lazy([]))
         | Recursive(typ_rec) => (
             typ_rec,
             lazy(needs_entries_of_itself(ctx_def, name, body)),
           )
         };
       let typ = Typ.unbound_to_unknown(ctx, typ);
       {
         written,
         peers: ctx,
         at: ctx,
         equation: typ,
         circle: false,
         previous,
         reexport: TPat.reexports(tpat, def),
         name,
         binder,
         params,
         def,
         kind,
         meaning,
         is_contractive,
         needs_entries_of_itself,
         typ,
         inside:
           phys_equal(inside, body)
             ? typ
             : Typ.unbound_to_unknown(
                 ctx,
                 Typ.temp(Rec(binder, Typ.type_function(params, inside))),
               ),
       };
     })
and close_in = (~scope, ~own, ~known=?, ctx: Ctx.t, ty: Typ.t): Typ.t =>
  if (!needs_closing(ty)) {
    ty;
  } else {
    let under = (tp, body) =>
      close_in(~scope, ~own, ~known?, Typ.bind_apart(ctx, tp), body);
    let visits = TypWalk.visits();
    let rec walk = (continue, ty) =>
      TypWalk.visit(
        visits,
        ty,
        () => {
          let (term, rewrap) = Typ.unwrap_written(ty);
          switch (term) {
          | Sig(Open(items)) =>
            Sig(
              Closed(
                closed_of_scopes(
                  sig_item_scopes_in(~scope, ~own, ~known?, ctx, items),
                ),
              ),
            )
            |> rewrap
          /* Infer labels where the tuple is written. A selection can
             itself yield a tuple, which already has its own labels. */
          | Path(Call(f, x)) =>
            let f = walk(continue, f);
            let input =
              Typ.path_value_type(ctx, f)
              |> Option.bind(~f=MatchedTyp.arrow(ctx))
              |> Option.value_map(
                   ~default=Typ.temp(Unknown(Internal)),
                   ~f=fst,
                 );
            rewrap(
              Path(Call(f, walk(continue, argument(ctx, input, x)))),
            );
          | Path(Select(p, ModuleStep, { term: Label(name), _ } as label)) =>
            let p = walk(continue, p);
            let keep = () => rewrap(Path(Select(p, ModuleStep, label)));
            let receiver = Typ.strip_wrappers(p);
            switch (Typ.written_tuple(receiver)) {
            | Entries(es) =>
              let es = TupleEntry.without_repeated_labels(es);
              Typ.project_entry(es, name)
              |> Option.value_map(~default=keep(), ~f=TupleEntry.value);
            | MayBeTuple => keep()
            | NoTuple =>
              /* A later view can restore the tuple type, but cannot
                 recover the field identity erased by an earlier ?. */
              let rec erased = p =>
                switch (Typ.written_term(Typ.strip_wrappers(p))) {
                | Path(Narrow(inner, t)) =>
                  Typ.is_unknown(ctx, t) || erased(inner)
                /* Only consecutive views describe this receiver. */
                | _ => false
                };
              erased(receiver) ? Typ.temp(Unknown(Internal)) : keep();
            };
          /* Infer labels only on a written tuple. Closing the receiver
             can also expose a tuple that already has its own labels. */
          | Path(Narrow(p, t)) =>
            let t = walk(continue, t);
            let p =
              (
                switch (Typ.written_tuple(Typ.strip_wrappers(p))) {
                | Entries(_) => argument(ctx, t, p)
                | MayBeTuple
                | NoTuple => p
                }
              )
              |> walk(continue);
            let keep = () => rewrap(Path(Narrow(p, t)));
            switch (Typ.written_tuple(Typ.strip_wrappers(p))) {
            | Entries(es) =>
              let parts =
                Known.entries(
                  List.map(es, ~f=e => Known.at(TupleEntry.value(e))),
                );
              let tuple = es => Typ.temp(Prod(es));
              Definition.argument(
                ~tuple,
                ctx,
                t,
                Path.ascribed(ctx, t, parts),
              )
              |> Option.value_or_thunk(~default=keep);
            | MayBeTuple
            | NoTuple => keep()
            };
          | Rec(tp, body) =>
            let names = TPat.tyvars_of(tp);
            let (_, _, closed) =
              close_recursive(
                ~scope,
                ~binder=tp,
                ~names,
                ~kind_of=
                  ty => Kinding.kind_of_typ(ctx, rewrap(Rec(tp, ty))),
                ~bind=typ_kind => Typ.bind_apart(~typ_kind, ctx, tp),
                ~read=
                  ctx =>
                    close_in(~scope, ~own=names @ own, ~known?, ctx, body),
                body,
              );
            Rec(tp, closed) |> rewrap;
          | Poly(tp, body) => Poly(tp, under(tp, body)) |> rewrap
          | TypAbs(tp, body) => TypAbs(tp, under(tp, body)) |> rewrap
          /* Terms as the user wrote them */
          | Unknown(_)
          | Sig(Closed(_)) => ty
          | Atom(_)
          | DrvQuoteTy(_)
          | Var(_)
          | TypeMember(_)
          | List(_)
          | Arrow(_)
          | Sum(_)
          | Prod(_)
          | Deferral
          | Label(_)
          | Parens(_)
          | Projector(_)
          | TypParamAp(_)
          | TypTuple(_)
          | Path(Select(_) | Literal(_) | Instantiate(_) | Hidden(_) | This)
          | ProdProjection(_)
          | ProdExtension(_) => continue(ty)
          };
        },
      );
    Typ.map_term(~f_typ=walk, ty);
  }
/* All the type names have sites by now. They become sibling references
   when the definition is put in the signature, including forward uses. */
and sig_item_scopes_in =
    (~scope, ~own, ~known=?, ctx: Ctx.t, items: list(Sig.t))
    : list(sig_item_scope) => {
  let declarations = Sig.declarations(items);
  let defs =
    List.filter_map(declarations, ~f=((item, declares)) =>
      switch (item.term, declares) {
      | (SigType(tp, Some(def)), Some(_)) => Some((tp, def))
      | (SigType(_), _)
      | (
          SigLet(_) | SigModule(_) | SigHole(_) | Invalid(_) | EmptyHole |
          MultiHole(_),
          _,
        ) =>
        None
      }
    );
  let types =
    List.fold(
      declarations, ~init=Ctx.TyVarMap.empty, ~f=(types, (item, declares)) =>
      switch (declares) {
      | Some((label, name)) when Sig.declares_type(item) =>
        Ctx.TyVarMap.set(types, ~key=name, ~data=Grammar.TypeRoot(label))
      | Some(_)
      | None => types
      }
    );
  /* Abstract members have no equation for the group reader. Their
     binding site and kind are already fixed by the signature. */
  let abstract =
    List.fold(
      declarations, ~init=Ctx.TyVarMap.empty, ~f=(m, (item, declares)) =>
      switch (item.term, declares) {
      | (SigType(_, None), Some((_, x))) when !Ctx.is_base_typ(x) =>
        Ctx.TyVarMap.set(m, ~key=x, ~data=item)
      | (SigType(_), _)
      | (
          SigLet(_) | SigModule(_) | SigHole(_) | Invalid(_) | EmptyHole |
          MultiHole(_),
          _,
        ) => m
      }
    );
  let prepare = (ctx, tp, def) =>
    TPat.in_previous_scope(tp, def) || Ctx.TyVarMap.is_empty(abstract)
      ? ctx
      : List.fold(Typ.free_vars(def), ~init=ctx, ~f=(ctx, x) =>
          switch (Ctx.TyVarMap.find(abstract, x)) {
          | Some(item) when Option.is_none(Ctx.lookup_tvar(ctx, x)) =>
            Typ.bind_sig_item(ctx, item)
          | Some(_)
          | None => ctx
          }
        );
  with_lines(
    ~read=
      (~pending, ctx, tp, def) =>
        resolve_in(~scope, ~own=pending @ own, ctx, tp, def),
    ~prepare,
    ctx,
    defs,
    read_signature(~scope, ~own, ~known?, ~types, ~declarations),
  );
}
and read_signature =
    (
      ~forward as _,
      ~scope,
      ~own,
      ~known=?,
      ~types,
      ~declarations,
      ctx,
      resolve: reader,
    ) =>
  List.folding_map(
    declarations,
    ~init=(ctx, types),
    ~f=((ctx, siblings), (written, declares)) => {
      let refer = Typ.to_member_refs(~siblings);
      /* The bindings for the items after this one. */
      let after = ctx =>
        switch (declares) {
        | Some((label, name)) =>
          let root: Grammar.member_root =
            Sig.declares_type(written) ? TypeRoot(label) : ValueRoot(label);
          (ctx, Ctx.TyVarMap.set(siblings, ~key=name, ~data=root));
        | None => (ctx, siblings)
        };
      let value = () => {
        let read =
          Sig.map_typ(
            ty =>
              close_in(~scope, ~own, ~known?, ctx, ty)
              |> Kinding.erase_kind_errors(~own, ~known?, ctx)
              |> Typ.unbound_to_unknown(ctx),
            declaration(written),
          );
        let closed =
          switch (Sig.read_item(read), declares) {
          | (Member(member), None) => Duplicate(member)
          | (NotAName, _) => NotAName
          | (Member(Val(_)), Some(_)) =>
            Item(
              Sig.map_typ(ty => refer(Typ.signature_member(ctx, ty)), read),
            )
          | (Member(_), Some(_)) => Item(Sig.map_typ(refer, read))
          | (Incomplete, _) =>
            /* Inputs captured by a hole can themselves be preceding
               abstract members. Close those names with the rest. */
            Item(Sig.map_typ(refer, close_hole(~own, ctx, read)))
          };
        let ctx_after =
          Option.is_some(declares) ? Typ.bind_sig_item(ctx, read) : ctx;
        (
          after(ctx_after),
          {
            written,
            closed,
            member:
              switch (closed) {
              | Item(_) => Sig.member_of_item(read)
              | Duplicate(_)
              | NotAName
              | BaseType => None
              },
            decl: None,
            ctx,
          },
        );
      };
      switch (written.term) {
      | SigType(tp, None)
          when
            Option.exists(TPat.alias_head(tp), ~f=((name, _, _)) =>
              Ctx.is_base_typ(name)
            ) => (
          (ctx, siblings),
          {
            written,
            closed: BaseType,
            member: None,
            decl: None,
            ctx,
          },
        )
      | SigType(_, None) => value()
      | SigType(tp, Some(def)) =>
        switch (resolve(ctx, tp, def)) {
        | None => value()
        | Some(decl) when Ctx.is_base_typ(decl.written) => (
            (ctx, siblings),
            {
              written,
              closed: BaseType,
              member: None,
              decl: Some(decl),
              ctx,
            },
          )
        | Some(decl) =>
          let label = TyVar.of_written(TyVar.written(decl.written));
          let typ = refer(Typ.signature_member(ctx, decl.equation));
          let ctx_after =
            switch (declares) {
            | Some((_, name)) =>
              bind(
                ctx,
                {
                  ...decl,
                  name,
                },
              )
            | None => ctx
            };
          (
            after(ctx_after),
            {
              written,
              closed:
                Option.is_some(declares)
                  ? Item({
                      ...written,
                      term:
                        SigType(TPat.rename(label, decl.binder), Some(typ)),
                    })
                  : Duplicate(TypeManifest(TyVar.written(label), typ)),
              member:
                Option.is_some(declares)
                  ? Some(TypeManifest(TyVar.written(label), decl.typ))
                  : None,
              decl: Some(decl),
              ctx,
            },
          );
        }
      | SigLet(_)
      | SigModule(_)
      | Invalid(_)
      | EmptyHole
      | SigHole(_)
      | MultiHole(_) => value()
      };
    },
  );

let resolve = (ctx, tp, def) =>
  resolve_in(~scope=closing(), ~own=[], ctx, tp, def);
let close = (~known=?, ctx, ty) =>
  close_in(~scope=closing(), ~own=[], ~known?, ctx, ty);
let sig_item_scopes = (~known=?, ctx, items) =>
  sig_item_scopes_in(~scope=closing(), ~own=[], ~known?, ctx, items);

let annotation = (~any_kind=false, ~known=?, ctx: Ctx.t, ty: Typ.t): Typ.t =>
  close(~known?, ctx, ty)
  |> Typ.forget_projectors
  |> Kinding.erase_kind_errors(~any_kind, ~known?, ctx);

let read = (~any_kind=?, ~known=?, ctx: Ctx.t, ty: Typ.t): Typ.t =>
  annotation(~any_kind?, ~known?, ctx, ty) |> Typ.unbound_to_unknown(ctx);

let bind_constructors = (ctx: Ctx.t, decl: t): Ctx.t =>
  decl.reexport
    ? ctx
    : (
      switch (
        ConstructorStaticsHelpers.constructors(~disputed=false, ctx, decl.typ)
      ) {
      | Some((param_groups, ctrs)) =>
        Ctx.add_ctrs_with_params(ctx, decl.name, param_groups, ctrs)
      | None => ctx
      }
    );

let with_module = (ctx, items, f) =>
  with_lines(
    ~read=
      (~pending, ctx, tp, def) =>
        resolve_in(~scope=closing(), ~own=pending, ctx, tp, def),
    ctx,
    TermBase.module_equations(items),
    f,
  );
