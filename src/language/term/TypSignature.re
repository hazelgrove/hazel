/* Resolve paths and open signatures in the context of their members. */

open TypSyntax;
open TypSubstitution;
open TypBinding;
open TypHead;
open TypNormal;

/* The head of the type of a module, where a path stands for one, and else of the
   type itself. */
let projection_head = (ctx: Ctx.t, path: t): t =>
  switch (path_value_type(ctx, path)) {
  | Some(ty) => head(ctx, ty)
  | None => head(ctx, path)
  };

let hidden_by = (~through=?, ctx, ty) =>
  Definition.hidden_by(~through?, Definition.scope(ctx), ty);

/* The one way to a signature, and whether it comes back to itself. */
let signature_head =
    (ctx, ty): option((bool, Grammar.signature(IdTagged.IdTag.t))) =>
  if (!Ctx.may_be_module(ty)) {
    None;
  } else {
    let (s, seen) = look(ctx, ty);
    switch (seen.head) {
    | Sig(_) =>
      switch (written_term(typ_of(s, seen.at))) {
      | Sig(signature) =>
        Some((Option.is_some(recursive_call(s, seen)), signature))
      | _ => None
      }
    /* No other type is a module's. */
    | _ => None
    };
  };

let hides_members = (~by_a_hole=?, ctx, ty) => {
  let s = Definition.scope(ctx);
  Definition.hides(~by_a_hole?, s, Definition.of_typ(s, ty));
};
let labels_end = (ctx, ty) => {
  let s = Definition.scope(ctx);
  Definition.labels_end(s, Definition.of_typ(s, ty));
};
let function_form = (ctx, ty) => {
  let s = Definition.scope(ctx);
  Definition.function_form(s, Definition.of_typ(s, ty));
};
let is_function = (ctx, ty) => Option.is_some(function_form(ctx, ty));
let grows = (ctx, ty) => {
  let s = Definition.scope(ctx);
  Question.grows(s, Definition.of_typ(s, ty));
};
let may_have_module = (ctx, ty) => {
  let s = Definition.scope(ctx);
  Definition.may_have_module(s, Definition.of_typ(s, ty));
};

/* Reading a prefix substitutes its own earlier type definitions. Only
   selecting through a sibling module (K.S) asks the surrounding scope
   what a name stands for. In that case the same items can read differently
   under shadowing. Inspecting what a signature hides always takes a scope. */
let has_module_ref =
  somewhere(~in_names=true, ty =>
    switch (written_term(ty)) {
    | TypeMember({ root: ValueRoot(_), _ }) => true
    | _ => false
    }
  );
let shared_readings: ObjectTable.t(list(Sig.t), option(Sig.prefix)) =
  ObjectTable.create();
let signatures_in: Ctx.t => ObjectTable.t(list(Sig.t), Sig.prefix) = {
  let of_scope = ObjectTable.create();
  let of_empty_scope = ObjectTable.create();
  ctx =>
    switch (Ctx.normal_scope(ctx)) {
    | [] => of_empty_scope
    | [_, ..._] as scope =>
      ObjectTable.find_or_add(of_scope, scope, ObjectTable.create)
    };
};

let rec signature_reading = (ctx, s): Sig.prefix => {
  let items = ClosedSig.items(Sig.closed(s));
  switch (items) {
  | [] => {
      Sig.items: lazy([]),
      lookup: _ => Sig.Missing,
    }
  | _ =>
    let read = scope =>
      Sig.read_in_order(
        items,
        ~f=read_item(scope, `Alone),
        /* Fold recursive forward edges even if the later member was
           read first. Otherwise the order in which clients ask for
           Even and Odd determines how far a cast unrolls them. */
        ~recursive=(~busy, name) => {
          let project = s =>
            temp(ProdProjection(temp(Sig(s)), Label.temp(Label(name))));
          if (busy || Option.is_some(folded(scope, project(s)))) {
            let receiver = Option.value(equations_of(s, name), ~default=s);
            Some(Sig.Manifest(project(receiver)));
          } else {
            None;
          };
        },
      );
    switch (
      ObjectTable.find_or_add(
        shared_readings,
        items,
        () => {
          let any = f =>
            List.exists(items, ~f=item =>
              Option.exists(Sig.typ_of_item(item), ~f)
            );
          if (!any(needs_owner)) {
            /* Without sibling references the items are already read. */
            Some({
              Sig.items: Lazy.from_val(items),
              lookup: root => Sig.lookup(Sig.members(items), root),
            });
          } else {
            any(has_module_ref) ? None : Some(read(Ctx.empty));
          };
        },
      )
    ) {
    | Some(prefix) => prefix
    | None =>
      ObjectTable.find_or_add(signatures_in(ctx), items, () => read(ctx))
    };
  };
}
and read_item = (ctx, owner, lookup, item): Sig.t => {
  let lookup =
    switch (owner) {
    | `Supplied(members) => Sig.lookup(members)
    | _ => lookup
    };
  let read = (~up, ~out, ~call, path, source: t) => {
    /* A sibling's definition is in the prefix. Move its free references
       under the signatures at the use, just as in substitution. Otherwise
       in {type T; type A=T; module K:{type T=Int; type B=A}} the inner
       T captures the outer T when A is replaced. */
    let here = t => up == 0 || !needs_owner(t) ? t : further_in(~by=up, t);
    /* A sibling supplies a definition, never an identity for a
       hidden member. Leave a recursive selection folded at its owner
       or, if independent of that owner, at the signature itself. */
    let rec select = (parent, left: t, path): t => {
      let projection = (): t =>
        switch (written_term(source)) {
        | Path(Select(_, TypeStep, label)) =>
          let parent =
            project(~last=ModuleStep, left, List.drop_last_exn(path));
          with_term(source, ProdProjection(parent, label));
        | _ => source
        };
      switch (path) {
      | [] => left
      | [name, ...more] =>
        switch (signature_head(ctx, left)) {
        | None => projection()
        | Some((is_recursive, s)) =>
          /* Following a module consumes a step even through a recursive
             signature. Select it as a value here. Projecting from the
             signature instead could pick a type of the same name, or
             display a type application as a call. Only the final type
             can need its recursive name. */
          switch (is_recursive, more) {
          | (true, []) => hides_members(ctx, left) ? source : projection()
          | _ =>
            let root =
              List.is_empty(more)
                ? Grammar.TypeRoot(name) : ValueRoot(name);
            switch (signature_reading(ctx, s).lookup(root)) {
            | Manifest(def) =>
              /* Each step leaves one signature. In K.L.S even L can
                 refer to a sibling. Give those references their owner
                 and continue to S, which can be independent of them. */
              let def =
                needs_owner(def) ? through(Lazy.force(parent), def) : def;
              switch (more) {
              | [] => def
              | _ =>
                let child =
                  lazy(
                    project(~last=ModuleStep, Lazy.force(parent), [name])
                  );
                select(child, def, more);
              };
            | Abstract(_) => source
            | Missing => Unknown(Internal) |> temp
            };
          }
        }
      };
    };
    switch (path) {
    | [] => source
    | _ when out > 0 || call => source
    | [name] =>
      switch (owner) {
      | `Signature(self) =>
        ProdProjection(here(self), Label.temp(Label(name))) |> temp
      | `Alone
      | `Supplied(_) =>
        switch (lookup(TypeRoot(name))) {
        | Abstract(_)
        | Missing => source
        | Manifest(ty) =>
          switch (written_term(ty)) {
          | ProdProjection(_) when IdTagged.is_temp(Grammar.written(ty)) =>
            Grammar.typ({
              ...Grammar.written(here(ty)),
              annotation: Grammar.written(source).annotation,
            })
          | _ => here(ty)
          }
        }
      }
    | [name, ...path] =>
      switch (lookup(ValueRoot(name))) {
      | Manifest(ty) =>
        let parent =
          lazy(
            temp(
              TypeMember({
                up,
                root: ValueRoot(name),
              }),
            )
          );
        select(parent, here(ty), path);
      | Abstract(_)
      | Missing => source
      }
    };
  };
  Sig.map_typ(map_dependencies_at(~f=read), item);
}
and read_items = (~owner, ctx, s): list(Sig.t) =>
  switch (owner) {
  | `Alone => Lazy.force(signature_reading(ctx, s).items)
  | `Module(self) =>
    List.map(
      ClosedSig.items(Sig.closed(s)),
      ~f=Sig.map_typ(through(self)),
    )
  | (`Supplied(_) | `Signature(_)) as view =>
    Lazy.force(
      Sig.read_in_order(
        ClosedSig.items(Sig.closed(s)),
        ~f=read_item(ctx, view),
      ).
        items,
    )
  }
and resolved_items = (~ctx=Ctx.empty, ~self: option(t)=?, s): list(Sig.t) =>
  read_items(
    ~owner=Option.value_map(self, ~default=`Alone, ~f=x => `Module(x)),
    ctx,
    s,
  )
and sig_members = (~ctx=Ctx.empty, ~self: option(t)=?, s): list(Sig.member) =>
  Sig.members(resolved_items(~ctx, ~self?, s))
and sig_member = (~ctx=Ctx.empty, ~self=?, s, root): Sig.meaning =>
  switch (self) {
  | None => signature_reading(ctx, s).lookup(root)
  | Some(path) =>
    switch (
      Sig.lookup(
        ~owner=path,
        Sig.members(ClosedSig.items(Sig.closed(s))),
        root,
      )
    ) {
    | Manifest(def) => Sig.Manifest(through(path, def))
    | other => other
    }
  }
and at_owner = (~owner=?, s, root, member: Sig.meaning): Sig.meaning =>
  switch (member, owner) {
  | (Abstract(_, label, params), _) => Abstract(owner, label, params)
  | (Manifest(def), Some(path)) when Option.is_some(dependency(def)) =>
    sig_member(~self=path, s, root)
  | (member, _) => member
  }
and member_at = (~owner=?, ctx, kind: Grammar.selection, s, name): Sig.meaning => {
  let root = Sig.root(kind, name);
  at_owner(~owner?, s, root, sig_member(~ctx, s, root));
};

let supplied_members = (~ctx, ~by, s) =>
  Sig.members(read_items(~owner=`Supplied(by), ctx, s));

let as_sig = (ctx: Ctx.t, ty: t): option(ClosedSig.t(Sig.t)) =>
  switch (signature_head(ctx, ty)) {
  | Some((_, s)) => Some(ClosedSig.of_items(resolved_items(~ctx, s)))
  /* No other type has members. */
  | _ => None
  };

let path_sig = (ctx: Ctx.t, path: t): option(ClosedSig.t(Sig.t)) =>
  as_sig(ctx, Option.value(path_value_type(ctx, path), ~default=path));

/* A path and a signature use the same member lookup. Only a path
   supplies an owner for abstract members and their dependants. */
let type_member = (ctx: Ctx.t, ty: t) => {
  let read = (~owner=?, signature, label) =>
    switch (signature) {
    | Some(items) => member_at(~owner?, ctx, TypeStep, Closed(items), label)
    | None => Sig.Missing
    };
  switch (written_term(ty)) {
  | Path(Select(owner, TypeStep, { term: Label(label), _ })) =>
    read(~owner, path_sig(ctx, owner), label)
  | ProdProjection(path, { term: Label(label), _ }) =>
    read(as_sig(ctx, path), label)
  | _ => Sig.Missing
  };
};

/* An abstract type function has an arity, and its parameters have no names
   outside of the signature. */
let hidden_path = (ctx, ty): option((t, string, int)) =>
  switch (written_term(ty)) {
  | Path(Select(_, TypeStep, _)) =>
    switch (type_member(ctx, ty)) {
    | Abstract(Some(owner), label, params) =>
      Some((owner, label, List.length(params)))
    | Abstract(None, _, _)
    | Manifest(_)
    | Missing => None
    }
  | _ => None
  };

/* A type of a module that comes back to itself and that needs the module, for a
   type that it hides, as `M.T` does in `module M : R` for
   `type R = {type U; module N : R; type T = (U, [N.T])}`: the module, its
   signature and the name. */
let folded_member = (ctx, ty): option((t, t, string)) =>
  switch (written_term(ty)) {
  | Path(Select(owner, TypeStep, { term: Label(label), _ })) =>
    let (s, seen) = look(ctx, ty);
    let is_of_owner = ({ what, _ }: Definition.need) =>
      switch (what) {
      | A_name(x) => List.mem(free_vars(owner), x, ~equal=TyVar.equal)
      | An_unknown(Self_outside(_)) => true
      | An_unknown(Around(_) | Self_around(_) | New(_))
      | Of_nobody => false
      };
    if (Option.is_some(recursive_call(s, seen))
        && List.exists(
             Definition.needs(s, Definition.of_typ(s, ty)),
             ~f=is_of_owner,
           )) {
      path_value_type(ctx, owner)
      |> Option.map(~f=signature => (owner, signature, label));
    } else {
      None;
    };
  | _ => None
  };

/* Only paths in annotations can read a value name. Look through nested
   holes, which can contain expressions with annotations of their own.
   VALID for good: this depends only on the written type. */
let may_read_root = {
  let table = ObjectTable.create();
  ty => {
    let found = ref(false);
    let visit = (continue, t: t) => {
      found :=
        found^
        || ObjectTable.find_or_add(table, t, () =>
             switch (written_term(t)) {
             | Path(_)
             | Unknown(Erased(_)) => true
             | _ =>
               ignore(continue(t));
               found^;
             }
           );
      t;
    };
    ignore(map_term(~f_typ=visit, ty));
    found^;
  };
};

let annotation_scope = (ctx, paths) => {
  let scope = Ctx.type_scope(ctx);
  paths
    ? scope
    : List.drop_while(
        scope,
        ~f=
          fun
          | Ctx.TVarEntry(_) => false
          | VarEntry(_)
          | TheoremEntry(_)
          | LivelitEntry(_)
          | ConstructorEntry(_) => true,
      );
};

/* Expressions in malformed types. VALID only in the scope of their
   annotations, so only the latest answer is kept. */
let resolved_exps:
  ObjectTable.t(TermBase.Exp.t, (bool, list(Ctx.entry), TermBase.Exp.t)) =
  ObjectTable.create();

let entry_of_arg = (ty: t): TupleEntry.t(t) =>
  switch (Grammar.written(ty)) {
  | { term: Prod([Labeled(_, l, value)]), annotation } =>
    Labeled(annotation, l, value)
  /* Only a single labeled entry encodes a labeled argument. */
  | _ => Unlabeled(ty)
  };

let rec resolve_vars =
        (~in_hole=false, ~on_line=(_, p) => p, ctx: Ctx.t, ty: t): t => {
  /* Only a value can root a module path. All selections in its
     receiver are submodules, whether parenthesized or bare. */
  let module_prefix = p =>
    TypWalk.map_value_path(
      ~written=true,
      ~in_type=resolve_vars(~in_hole, ~on_line, ctx),
      (go, p) => {
        let (term, wrap) = unwrap_written(p);
        switch (term) {
        | Path(Select(q, _, l)) =>
          go(Path(Select(q, ModuleStep, l)) |> wrap)
        | TypParamAp(f, a) => go(Path(Call(f, a)) |> wrap)
        /* In a value call a comma list is one tuple, with its labels. */
        | TypTuple(ts) => go(Prod(List.map(ts, ~f=entry_of_arg)) |> wrap)
        | Prod(_)
        | Path(_)
        | Parens(_)
        | Projector(_) => go(p)
        | _ =>
          switch (name_token(term)) {
          | None => resolve_vars(~in_hole, ~on_line, ctx, p)
          | Some(x) =>
            switch (Ctx.lookup_root_in_term(ctx, x)) {
            | Some(name) when !TyVar.equal(x, name) => Var(name) |> wrap
            | _ => p
            }
          }
        };
      },
      p,
    );
  let under = (tp, body) => {
    let (ctx, tp) = bind_tpat_abstract(~site=false, ctx, tp);
    (tp, resolve_vars(~in_hole, ~on_line, ctx, body));
  };
  /* In steps, as a written type can be deep ([normalize]). */
  let visits = TypWalk.visits();
  let rec go = (ty: t): Trampoline.t(t) =>
    visit_in_steps(visits, ty, () => step(ty))
  and step = (ty: t): Trampoline.t(t) => {
    let return = (ty: t) => Trampoline.return(ty);
    let (term, rewrap) = unwrap_written(ty);
    switch (term) {
    /* An elaborated part can be checked again in its own context.
       A value outside that scope has only the erased type. */
    | Unknown(Erased(path)) =>
      return(
        Option.is_some(hidden_path(ctx, fst(head_and_args(path))))
          ? path : ty,
      )
    | Var(x) =>
      return(
        switch (Ctx.lookup_in_term(ctx, x)) {
        | Some(name) => Var(name) |> rewrap
        | None => ty
        },
      )
    | Path(Select(left, kind, label)) =>
      return(Path(Select(module_prefix(left), kind, label)) |> rewrap)
    | Poly(tp, body) =>
      let (tp, body) = under(tp, body);
      return(Poly(tp, body) |> rewrap);
    | TypAbs(tp, body) =>
      let (tp, body) = under(tp, body);
      return(TypAbs(tp, body) |> rewrap);
    | Rec(tp, body) =>
      let (tp, body) = under(tp, body);
      return(Rec(tp, body) |> rewrap);
    | Sig(Open(items)) =>
      return(
        Sig(Open(resolve_vars_in_items(~in_hole, ~on_line, ctx, items)))
        |> rewrap,
      )
    /* Leaves: no type variables in them. */
    | Deferral
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | TypeMember(_) => return(ty)
    /* A multihole may hold types, and expressions, which may bind names of
       their own. */
    | Unknown(_)
    | Path(_) =>
      return(
        map_term(
          ~f_exp=(_, e) => resolve_vars_in_exp(ctx, e),
          ~f_typ=
            (continue, part) =>
              phys_equal(part, ty)
                ? continue(part) : Trampoline.run(go(part)),
          ty,
        ),
      )
    /* No item of a closed signature is in scope in another, so all are in this one. */
    | Sig(Closed(_))
    | ProdProjection(_)
    | List(_)
    | Arrow(_)
    | Sum(_)
    | Prod(_)
    | Parens(_)
    | Projector(_)
    | ProdExtension(_)
    | TypParamAp(_)
    | TypTuple(_) => map_in_steps(TypWalk.map_parts(_, ty), go)
    };
  };
  Trampoline.run(go(ty));
}
/* resolve_vars in `type tp = def`, and ctx with its name as written: a name to
   leave to what the declaration is part of. */
and resolve_vars_in_decl =
    (~on_line=(_, p) => p, ~forward=Fn.id, ctx: Ctx.t, tp: TPat.t, def: t)
    : (Ctx.t, TPat.t, t) => {
  let (head, params) = head_and_params(tp);
  let bound_as = kind =>
    keep_written(
      ~arity=List.length(params),
      ~kind,
      ctx,
      TPat.unwrap_parens(head),
    );
  let (def_ctx, params) =
    List.fold_map(
      params,
      ~init=
        TPat.in_previous_scope(tp, def) ? ctx : forward(bound_as(Abstract)),
      ~f=(ctx, p) =>
      bind_tpat_abstract(~site=false, ctx, p)
    );
  let def = resolve_vars(~in_hole=true, ~on_line, def_ctx, def);
  let rec with_params = (tp: TPat.t): TPat.t =>
    switch (tp.term) {
    | Nonrec(inner) => {
        ...tp,
        term: Nonrec(with_params(inner)),
      }
    | Parens(inner) => {
        ...tp,
        term: Parens(with_params(inner)),
      }
    | Param(head, _) => {
        ...tp,
        term: Param(head, params),
      }
    | Var(_)
    | Tuple(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => tp
    };
  let below =
    switch (TPat.tyvar_of_utpat(head), declared_sum(def_ctx, def)) {
    | (Some(name), Some(ctrs)) =>
      let ctx =
        bound_as(Singleton(type_function(params, Sum(ctrs) |> temp)));
      Ctx.add_ctrs_with_params(ctx, name, [params], ctrs);
    | _ => bound_as(Abstract)
    };
  (below, with_params(tp), def);
}
/* Type equations see all the type names. A value member roots the paths
   after it. Each is bound by its
   site, as a declaration in the program is, which is how closing the
   signature knows its mentions (to_member_refs). In a type hole the
   signature is still source. Like the other local binders, its items
   must still work when a step copies them with fresh ids. */
and resolve_vars_in_items =
    (~in_hole, ~on_line, ctx: Ctx.t, items: list(Sig.t)): list(Sig.t) => {
  let declarations = Sig.declarations(items);
  let forward =
    forward_scope(~by_site=!in_hole, TermBase.signature_heads(items));
  declarations
  |> List.folding_map(~init=ctx, ~f=(ctx, (item: Sig.t, declares)) =>
       switch (item.term) {
       | SigType(tp, Some(def)) when in_hole && Option.is_some(declares) =>
         let (ctx, tp, def) =
           resolve_vars_in_decl(
             ~on_line,
             ~forward=c => forward(c, def),
             ctx,
             tp,
             def,
           );
         (
           ctx,
           {
             ...item,
             term: SigType(tp, Some(def)),
           }: Sig.t,
         );
       | SigType(tp, def) =>
         let outer =
           switch (declares) {
           | Some((_, name)) => bind_named(ctx, ~name, tp, Abstract)
           | None => ctx
           };
         let previous = Option.exists(def, ~f=TPat.in_previous_scope(tp));
         let inside =
           previous
             ? ctx : Option.value_map(def, ~default=outer, ~f=forward(outer));
         let (ctx_def, tp') = bind_member_params(inside, tp);
         let def =
           Option.map(def, ~f=resolve_vars(~in_hole, ~on_line, ctx_def));
         let item: Sig.t = {
           ...item,
           term: SigType(tp', def),
         };
         (outer, item);
       | SigLet(_)
       | SigModule(_)
       | SigHole(_)
       | Invalid(_)
       | EmptyHole
       | MultiHole(_) =>
         let item: Sig.t =
           switch (item.term) {
           | SigLet(p) => {
               ...item,
               term: SigLet(on_line(ctx, p)),
             }
           | SigModule(_)
           | SigType(_)
           | SigHole(_)
           | Invalid(_)
           | EmptyHole
           | MultiHole(_) => item
           };
         let item' =
           TermBase.Sig.map_term(
             ~f_typ=(_, ty) => resolve_vars(~in_hole, ~on_line, ctx, ty),
             item,
           );
         /* TypeDecl closes the signature before any projection can inspect it. */
         let below =
           switch (declares, Sig.declared_value(item')) {
           | (Some(_), Some((name, _))) when in_hole =>
             keep_values_written(ctx, [name])
           | (Some(_), Some((name, id))) =>
             bind_var(ctx, ~name, ~id, ~typ=temp(Unknown(Internal)), ())
             |> fst
           | _ => ctx
           };
         (below, item');
       }
     );
}
/* resolve_vars in the types of an expression that is part of a type. A name
   that the expression binds itself is left to statics, which names it when it
   checks the expression, as are the names that a signature's line in it
   quantifies.

   Statics resolves an annotation each time it looks at it, and an expression
   nested in types once more for each type around it. What is resolved already
   is taken as it is, so that this does not grow with the nesting. */
and resolve_vars_in_exp = (ctx: Ctx.t, exp: TermBase.Exp.t): TermBase.Exp.t => {
  switch (ObjectTable.find(resolved_exps, exp)) {
  | Some((paths, known, resolved))
      when phys_equal(known, annotation_scope(ctx, paths)) => resolved
  | Some(_)
  | None =>
    let paths = ref(false);
    let note = ty => paths := paths^ || may_read_root(ty);
    let resolved =
      map_types_in_exp(
        {
          f_typ: (ctx, ty) => {
            note(ty);
            resolve_vars(~in_hole=true, ctx, ty);
          },
          f_binder: (ctx, tp) => keep_written(ctx, tp),
          f_decl: (~forward, ctx, tp, def) => {
            note(def);
            resolve_vars_in_decl(~forward, ctx, tp, def);
          },
        },
        ctx,
        exp,
      );
    let answer = (paths^, annotation_scope(ctx, paths^), resolved);
    ObjectTable.set(resolved_exps, exp, answer);
    ObjectTable.set(resolved_exps, resolved, answer);
    resolved;
  };
};

let resolve_vars = (~on_line=?, ctx, ty) => resolve_vars(~on_line?, ctx, ty);

let resolve_builtin_alias = (ctx, e: Ctx.tvar_entry, ty) => {
  /* The declaration already binds its own recursive name in
     named. Resolving the rec as a second binder would shadow it. */
  let (term, rewrap) = unwrap_written(ty);
  switch (term) {
  | Rec(binder, body)
      when
        Option.equal(
          TyVar.equal,
          TPat.tyvar_of_utpat(binder),
          Some(e.in_term),
        ) =>
    rewrap(Rec(TPat.rename(e.name, binder), resolve_vars(ctx, body)))
  /* Only a Rec binding this declaration can reuse its site.
     Every other form, including an unrelated Rec, introduces
     its own binders through ordinary resolution. */
  | _ => resolve_vars(ctx, ty)
  };
};

let is_module = (ctx, ty) => Option.is_some(signature_head(ctx, ty));

/* A call through a sibling can have a manifest result. Read it
   while the sibling still has its binding. Abstract selections retain
   the call and close relative to the same signature. */
let has_call =
  TypWalk.somewhere(t =>
    switch (written_term(t)) {
    | Path(Call(_)) => true
    | _ => false
    }
  );
let signature_member = (ctx, ty) => has_call(ty) ? normalize(ctx, ty) : ty;

let head_sig = (ctx, ty) => Option.map(signature_head(ctx, ty), ~f=snd);

/* An explicit view can be required to pass a wider module. Keep it
   in the spelling. It installs no new identity (canonical_path). */
let value_view = (ctx, path, ty) =>
  is_module(ctx, ty) ? temp(Path(Narrow(path, ty))) : path;

/* The definition of the type member the path [ty] names, as its signature
   gives it; None if it is no path to one. */
let member_definition = (ctx: Ctx.t, ty: t): option(t) =>
  switch (type_member(ctx, ty)) {
  | Manifest(def)
      when Option.is_some(selection(ty)) || Option.is_none(dependency(def)) =>
    Some(def)
  | _ => None
  };

let path_definition = (ctx: Ctx.t, ty: t): t =>
  Option.value_or_thunk(member_definition(ctx, ty), ~default=() =>
    head(ctx, ty)
  );
