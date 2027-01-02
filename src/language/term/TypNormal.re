/* Normalize the parts of a type, folding recursive calls. */

open TypSyntax;
open TypSubstitution;
open TypBinding;
open TypDisplay;
open TypHead;

/* What [normalize] has made of each type.

   VALID by the type names in scope, and what has a name of [own] by [own]. */
type normal_forms = {
  /* The names that recursive types on the way have for themselves, which stay. */
  own: list(TyVar.t),
  made: TypWalk.visits(t),
  /* By the names of ctx. */
  named: Hashtbl.t(TyVar.t, t),
  /* Applications, entries and members, by their hash: one is another object for
     each way to it. Those that have a name of [own] are of that one alone. */
  applied: Hashtbl.Poly.t(TypHash.t, t),
  applied_to_own: Hashtbl.Poly.t(TypHash.t, t),
  /* Recursive types that are a call. */
  recursive: TypWalk.visits(t),
  /* For the arguments of a name that a type was called by, None in there: the
     types that these are called by keep theirs as written. Else
     `type T = F(T)` would have a name in a name without an end. */
  in_names: option(Lazy.t(normal_forms)),
  /* Inside of an ill-kinded type, which a `?` holds ([ill_kinded]). */
  is_held: bool,
};
let new_normal_forms = (~is_held=false, own) => {
  let tables = in_names => {
    is_held,
    own,
    made: TypWalk.visits_keeping(~after=0),
    named: Hashtbl.create((module TyVar)),
    applied: Hashtbl.Poly.create(),
    applied_to_own: Hashtbl.Poly.create(),
    recursive: TypWalk.visits_keeping(~after=0),
    in_names,
  };
  tables(Some(lazy(tables(None))));
};
/* A reset releases both scopes together. Keep object keys weak and only
   retain the names of the scope. Hash keys belong to one call. */
let of_empty_scope = TypHash.global_cache(() => new_normal_forms([]));
let normal_forms_in: Ctx.t => normal_forms = {
  let of_scope = TypHash.global_cache(ObjectTable.create);
  ctx =>
    switch (Ctx.normal_scope(ctx)) {
    | [] => of_empty_scope^
    | [_, ..._] as scope =>
      ObjectTable.find_or_add(of_scope^, scope, () => new_normal_forms([]))
    };
};
[@for_tests]
let forms_held = (ctx: Ctx.t): int => {
  let held = ({ named, applied, applied_to_own, _ }: normal_forms) =>
    Hashtbl.length(named)
    + Hashtbl.length(applied)
    + Hashtbl.length(applied_to_own);
  let forms = normal_forms_in(ctx);
  held(forms)
  + Option.value_map(forms.in_names, ~default=0, ~f=forms =>
      held(Lazy.force(forms))
    );
};
/* The same change of scope or lifetime applies to arguments in display
   names. Those arguments keep their own arguments as written. */
let map_forms = (forms: normal_forms, ~f) => {
  ...f(forms),
  in_names:
    Option.map(forms.in_names, ~f=inner => lazy(f(Lazy.force(inner)))),
};
let for_one_call = forms =>
  map_forms(forms, ~f=forms =>
    {
      ...forms,
      applied: Hashtbl.Poly.create(),
      applied_to_own: Hashtbl.Poly.create(),
    }
  );
/* A type that names nothing is the same in every scope, so it is made once for all
   (as Definition.facts). Not one that is held, or inside a recursive type, which it
   can have written out in it. */
let forms_for = (forms: normal_forms, ty: t): normal_forms =>
  !forms.is_held
  && List.is_empty(forms.own)
  && List.is_empty(mentioned_vars(ty))
  && List.is_empty(TypWalk.hidden_in(ty))
  && !needs_owner(ty)
    ? switch (forms.in_names, of_empty_scope^.in_names) {
      | (None, Some(in_names)) => for_one_call(Lazy.force(in_names))
      | (None, None)
      | (Some(_), None | Some(_)) => for_one_call(of_empty_scope^)
      }
    : forms;

/* [map(f)] where [f] takes steps (Trampoline), one type after the other. What [map] asks
   [f] of may not depend on what [f] says: all that it asks for is made first, and put in
   if any of it is another type. */
let map_in_steps =
    (map: (t => t) => 'a, f: t => Trampoline.t(t)): Trampoline.t('a) => {
  let asked = ref([]);
  let as_it_is =
    map(ty => {
      asked := [ty, ...asked^];
      ty;
    });
  let put_in = made => {
    let rest = ref(made);
    map(ty =>
      switch (rest^) {
      | [made, ...others] =>
        rest := others;
        made;
      /* It asks for as many as before. */
      | [] => ty
      }
    );
  };
  let rec go = (~is_other=false, made, tys) =>
    switch (tys) {
    | [] => Trampoline.return(is_other ? put_in(List.rev(made)) : as_it_is)
    | [ty, ...tys] =>
      Trampoline.Syntax.(
        let.trampoline ty' = Trampoline.Next(() => f(ty));
        go(~is_other=is_other || !phys_equal(ty, ty'), [ty', ...made], tys);
      )
    };
  go([], List.rev(asked^));
};
let concat_in_steps = (f: 'a => Trampoline.t(list('b)), xs: list('a)) => {
  let rec go = (made, xs) =>
    switch (xs) {
    | [] => Trampoline.return(List.concat(List.rev(made)))
    | [x, ...xs] =>
      Trampoline.Syntax.(
        let.trampoline ys = Trampoline.Next(() => f(x));
        go([ys, ...made], xs);
      )
    };
  go([], xs);
};
/* TypWalk.visit, and what a table has of a key, for what is found in steps. */
let visit_in_steps =
    (visits: TypWalk.visits(t), ty: t, find: unit => Trampoline.t(t))
    : Trampoline.t(t) =>
  if (TypWalk.is_long(visits)) {
    let table = TypWalk.table_for([ty], visits);
    switch (ObjectTable.find(table, ty)) {
    | Some(found) => Trampoline.return(found)
    | None =>
      Trampoline.Syntax.(
        let.trampoline found = find();
        ObjectTable.set(table, ty, found);
        Trampoline.return(found);
      )
    };
  } else {
    find();
  };
let find_or_add_in_steps = (table, key, find: unit => Trampoline.t('a)) =>
  switch (Hashtbl.find(table, key)) {
  | Some(found) => Trampoline.return(found)
  | None =>
    Trampoline.Syntax.(
      let.trampoline found = find();
      Hashtbl.set(table, ~key, ~data=found);
      Trampoline.return(found);
    )
  };

/* The type of the module at a path, unreduced. A maker is never run to find it:
   the result that it declares says it. None if [path] is no module's. */
let path_value_type = (ctx: Ctx.t, path: t): option(t) => {
  open Util.OptUtil.Syntax;
  let s = Definition.scope(ctx);
  let* p = Definition.path_of_typ(s, path);
  Option.map(Lazy.force(p.typ), ~f=typ_of(s));
};

/* A recursive member can stand alone when it uses only manifest types.
   Keep just the equations it reaches. Including unrelated members can
   put the value being cast back inside its own type, and can bring
   names into a result that should have left scope. */
let equations_of = (s, label): option(TermBase.signature) => {
  let items = Sig.closed(s);
  let members = Sig.members(ClosedSig.items(items));
  let reached = Hash_set.create((module String));
  let independent = ref(true);
  let rec visit = name =>
    if (!Hash_set.mem(reached, name)) {
      Hash_set.add(reached, name);
      switch (Sig.lookup(members, TypeRoot(name))) {
      | Manifest(body) =>
        ignore(
          map_member_refs(
            ~f=
              ({ root, _ }, ty) => {
                switch (root) {
                | TypeRoot(name) => visit(name)
                | ValueRoot(_) => independent := false
                };
                ty;
              },
            body,
          ),
        )
      | Abstract(_)
      | Missing => independent := false
      };
    };
  visit(label);
  independent^
    ? Some(
        Closed(
          ClosedSig.filter(
            item =>
              Sig.declares_type(item)
              && Option.exists(Sig.declared_by(item), ~f=((name, _)) =>
                   Hash_set.mem(reached, name)
                 ),
            items,
          ),
        ),
      )
    : None;
};

/* RULE. [ty] written out, with no name of ctx for a type: by its head, with its
   parts written out, unless a call of it comes back to itself
   (Question.recursive_call). Then it stays the first that does, with its arguments
   and its definition written out. An abstract type `P.T` stays, and so does what a
   signature says of its own members.

   It ends: nothing is gone into below a call that comes back but the text of its
   definition, where its name stays (`own`), and its arguments; and what does not
   come back is a finite tree. No judgment asks for this form. It is for a program
   that runs, which has no names of types, and for what is shown.

   What it was called on the way, it still is (IdTagged.called).

   A type can be as deep as a program is long, and this is asked for where statics is
   as deep in the program already. So it goes in steps (Trampoline), with nothing on
   the stack for a type that waits for its parts. */
let normalize = (scope: Ctx.t, ty: t): t => {
  open Trampoline.Syntax;
  let return = Trampoline.return;
  let typ = (ty: t) => return(ty);
  /* A pending extension has no product head to tell recursive_call
     which fields lead back to it. Keep the outer constraint once. */
  let extending = ref([]);
  let rec out = (forms, ctx, ty: t): Trampoline.t(t) =>
    switch (written_term(ty)) {
    | Parens(ty)
    | Projector(_, ty) => out(forms, ctx, ty)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | Deferral
    | TypeMember(_)
    | Unknown(Dynamic | Internal | SynSwitch | Erased(_)) => return(ty)
    | _ =>
      visit_in_steps(
        forms.made,
        ty,
        () => {
          let.trampoline made = by_term(forms, ctx, ty);
          /* It is written out already. */
          ObjectTable.set(
            TypWalk.table_for([made], forms.made),
            made,
            made,
          );
          return(made);
        },
      )
    }
  and by_term = (forms, ctx, ty: t): Trampoline.t(t) =>
    switch (written_term(ty)) {
    | Var(x)
        when List.mem(forms.own, x, ~equal=TyVar.equal) || !is_bound(ctx, x) =>
      return(ty)
    /* Only type bindings belong here. A value can root a path, but a
       non-module value need not even be in Ctx.normal_scope. */
    | Var(x) when Option.is_some(Ctx.lookup_tvar(scope, x)) =>
      find_or_add_in_steps(forms.named, x, () => by_head(forms, ctx, ty))
    /* A binder inside the type has a fresh name on each reading. */
    | Var(_) => by_head(forms, ctx, ty)
    /* Held (ill_kinded), so its names leave their scope as others do. Once: in
       `type F(a) = {let x : F}` the F that has no argument holds itself. */
    | Unknown(Hole(MultiHole([Typ(_)]))) when forms.is_held =>
      return(temp(Unknown(Internal)))
    | Unknown(Hole(MultiHole([Typ(held)]))) =>
      let forms = new_normal_forms(~is_held=true, forms.own);
      let.trampoline held = Trampoline.Next(() => out(forms, ctx, held));
      typ(with_term(ty, Unknown(Hole(MultiHole([Typ(held)])))));
    | Unknown(_) => return(ty)
    | TypTuple(_) => out_parts(forms, ctx, ty)
    /* What it is of is said by the signature around it. */
    | Path(_) when needs_owner(ty) =>
      map_in_steps(TypWalk.map_path_types(_, ty), out(forms, ctx))
    | TypParamAp(_)
    | ProdProjection(_)
    | ProdExtension(_) when needs_owner(ty) => out_parts(forms, ctx, ty)
    | TypParamAp(_)
    | Path(_)
    | ProdProjection(_) =>
      switch (hash_for_cast(ty)) {
      | Some(hash) =>
        let has_own =
          !List.is_empty(forms.own)
          && List.exists(
               free_vars(ty),
               ~f=List.mem(forms.own, ~equal=TyVar.equal),
             );
        let table = has_own ? forms.applied_to_own : forms.applied;
        find_or_add_in_steps(table, hash, () => by_head(forms, ctx, ty));
      | None => by_head(forms, ctx, ty)
      }
    | Atom(_)
    | DrvQuoteTy(_)
    | List(_)
    | Arrow(_)
    | TypAbs(_)
    | Deferral
    | Sum(_)
    | Prod(_)
    | Label(_)
    | Parens(_)
    | Projector(_)
    | Rec(_)
    | Poly(_)
    | ProdExtension(_)
    | Sig(_)
    | TypeMember(_) => by_head(forms, ctx, ty)
    }
  and out_parts = (forms, ctx, ty: t): Trampoline.t(t) =>
    map_in_steps(TypWalk.map_parts(_, ty), out(forms, ctx))
  and by_head = (forms, ctx, ty: t): Trampoline.t(t) => {
    let (s, seen) = look(ctx, ty);
    let.trampoline made =
      switch (own_name(forms, ctx, seen), recursive_call(s, seen)) {
      | (Some(x), _) => return(temp(Var(x)))
      | (None, Some(c)) => call(forms, ctx, typ_of(s, Closure(c)))
      | (None, None) =>
        /* One object, whatever led to it. */
        let head = head(ctx, ty);
        /* An extension waiting for a label still constrains a cast. Keep
           the two operands with their names resolved. An ordinary hole
           or an ill-formed extension still normalizes to an unknown. */
        switch (seen.pending_extension) {
        | Some(c) when !List.mem(extending^, c.part, ~equal=phys_equal) =>
          let outer = extending^;
          extending := [c.part, ...outer];
          let.trampoline pending =
            out_parts(forms, ctx, typ_of(s, Closure(c)));
          extending := outer;
          return(has_label_hole(pending) ? pending : head);
        | _ => visit_in_steps(forms.made, head, () => parts(forms, ctx, head))
        };
      };
    let.trampoline names =
      concat_in_steps(called(forms, ctx, s), seen.calls);
    return(also_called(IdTagged.called(ty) @ names, made));
  }
  /* The names of what was reduced, at the arguments that they are given there. A
     type function has those of all that it stands for: `C(Int)` is also `A(Int)`
     for `type B = A in type C = B`. */
  and called =
      (forms, ctx, s, ~args=[], c: Definition.closure)
      : Trampoline.t(list(IdTagged.IdTag.called)) => {
    switch (c.part.form) {
    | Apply(fn, xs) =>
      /* Ask the callee at its arguments. Writing it out and reading it back
         loses its head, so a chain of calls through entries is followed from
         the start again for every name on the way. */
      let fn = Definition.value(s, fn, c.env);
      let uses =
        Definition.uses_of_parameters(
          s,
          ~params=List.length(xs),
          ~entry=[],
          fn,
        );
      /* An argument that is not needed is not gone through. */
      let arg = (i, x) => {
        let ty = typ_of(s, Definition.value(s, x, c.env));
        switch (forms.in_names, List.nth(uses, i)) {
        | (Some(forms), Some(Compatible | Exact)) =>
          Trampoline.Next(() => out(Lazy.force(forms), ctx, ty))
        | (Some(_), Some(Idle) | None)
        | (None, _) => return(ty)
        };
      };
      let.trampoline xs =
        concat_in_steps(
          ((i, x)) => {
            let.trampoline x = arg(i, x);
            return([x]);
          },
          List.mapi(xs, ~f=Tuple2.create),
        );
      let args = [argument_group(xs), ...args];
      let { calls, at, _ }: Definition.seen = Definition.look(s, fn);
      let itself =
        switch (at) {
        | Closure(at) => [at]
        | Unknown_type(_)
        | Made(_) => []
        };
      concat_in_steps(called(forms, ctx, s, ~args), calls @ itself);
    | _ =>
      switch (name_of(typ_of(s, Closure(c)))) {
      | None => return([])
      /* It has no such name further out. */
      | Some(name)
          when
            Option.exists(var_of(name), ~f=x =>
              List.mem(forms.own, x, ~equal=TyVar.equal)
            ) =>
        return([])
      | Some(name) =>
        List.map(called_by(ctx, name), ~f=called =>
          {
            ...called,
            args,
          }
        )
        |> return
      }
    };
  }
  /* A call that comes back to itself. */
  and call = (forms, ctx, ty: t): Trampoline.t(t) =>
    switch (written_term(ty)) {
    | Parens(ty)
    | Projector(_, ty) => call(forms, ctx, ty)
    | Var(x) =>
      Ctx.lookup_alias(ctx, x)
      |> Option.value_map(~default=return(ty), ~f=call(forms, ctx))
    | Rec(tp, body) =>
      let forms = forms_for(forms, ty);
      visit_in_steps(forms.recursive, ty, () =>
        recursive(forms, ctx, ty, tp, body)
      );
    | TypParamAp(fn, arg) =>
      let.trampoline fn = Trampoline.Next(() => out(forms, ctx, fn));
      let.trampoline arg =
        map_in_steps(f => TypDeferral.map_slots(~f, arg), out(forms, ctx));
      return(apply_written_abs(with_term(ty, TypParamAp(fn, arg))));
    | ProdProjection(of_, label) =>
      let.trampoline of_ = Trampoline.Next(() => out(forms, ctx, of_));
      typ(with_term(ty, ProdProjection(of_, label)));
    | ProdExtension(_) => out_parts(forms, ctx, ty)
    | Path(Select(owner, TypeStep, { term: Label(name), _ } as label)) =>
      let equations =
        path_value_type(ctx, owner)
        |> Option.bind(~f=signature =>
             switch (written_term(head(ctx, signature))) {
             | Sig(s) => equations_of(s, name)
             /* Only a signature has a closed list of member equations to project from. */
             | _ => None
             }
           );
      switch (equations) {
      | Some(s) =>
        call(forms, ctx, temp(ProdProjection(temp(Sig(s)), label)))
      /* A hidden type or a value member still needs this module. */
      | None => return(ty)
      };
    | _ => return(ty)
    }
  /* The name of a recursive type around this one that it is, by any call. */
  and own_name = (forms, ctx, { calls, _ }: Definition.seen) =>
    List.find(forms.own, ~f=x =>
      Option.exists(Ctx.lookup_alias(ctx, x), ~f=ty =>
        List.exists(calls, ~f=c => phys_equal(c.part, Part.of_typ(ty)))
      )
    )
  and recursive = (forms, ctx, ty: t, tp, body): Trampoline.t(t) => {
    let (_, tp, body) = under_binder(ctx, tp, body);
    /* Its body is read where the name is its own, so that `T..a` is an entry
       and not one of a variable. */
    let ctx =
      List.fold(TPat.tyvars_of(tp), ~init=ctx, ~f=(ctx, name) =>
        Ctx.extend_alias(ctx, name, TPat.rep_id(tp), temp(Rec(tp, body)))
      );
    let names = TPat.tyvars_of(tp);
    let inside = forms => {
      ...forms,
      own: names @ forms.own,
      made: TypWalk.under(names, forms.made),
      applied_to_own: Hashtbl.Poly.create(),
      recursive: TypWalk.under(names, forms.recursive),
    };
    let forms = map_forms(forms, ~f=inside);
    let.trampoline body = Trampoline.Next(() => out(forms, ctx, body));
    let is_used =
      List.exists(names, ~f=x =>
        List.mem(free_vars(body), x, ~equal=TyVar.equal)
      );
    /* Question.recursive_call can say yes where no part has the name in the end. */
    typ(is_used ? with_term(ty, Rec(tp, body)) : body);
  }
  /* The parts of a head. */
  and parts = (forms, ctx, ty: t): Trampoline.t(t) => {
    let under = (tp, body) => {
      let (inner, tp, body) = under_binder(ctx, tp, body);
      let names = TPat.tyvars_of(tp);
      let under = forms => {
        ...forms,
        made: TypWalk.under(names, forms.made),
        recursive: TypWalk.under(names, forms.recursive),
      };
      let forms = map_forms(forms, ~f=under);
      let.trampoline body = Trampoline.Next(() => out(forms, inner, body));
      return((tp, body));
    };
    switch (written_term(ty)) {
    | TypAbs(tp, body) =>
      let.trampoline (tp, body) = under(tp, body);
      typ(with_term(ty, TypAbs(tp, body)));
    | Poly(tp, body) =>
      let.trampoline (tp, body) = under(tp, body);
      typ(with_term(ty, Poly(tp, body)));
    /* An item that declares no member is dropped, except a hole, which could
       declare any. A reference to a sibling stays, so this shows `let x : T` as
       written. */
    | Sig(s) =>
      let kept =
        Sig.closed(s)
        |> ClosedSig.filter(item =>
             Option.is_some(Sig.member_of_item(item)) || Sig.is_hole(item)
           );
      let.trampoline items =
        map_in_steps(
          f => ClosedSig.map(Sig.map_typ(f), kept),
          out(forms, ctx),
        );
      typ(with_term(ty, Sig(Closed(items))));
    /* An abstract type, by the name of its module. */
    | Path(_)
    | Var(_)
    | Unknown(_) => return(ty)
    | _ => out_parts(forms, ctx, ty)
    };
  };
  Trampoline.run(out(for_one_call(normal_forms_in(scope)), scope, ty));
};
