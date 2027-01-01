/* Substitute types while avoiding capture by local binders. */

open Util;
open TypSyntax;

/* The binder [tp], which may be a group `a, b`, and its scope [body], with each
   variable that would capture one free in what is substituted for [x] in the
   scope renamed. A scope is a type here, and an expression in DHExp.ty_subst:
   [subst] substitutes in it, and [free_vars] are those of it. [beside] are
   the names bound with [tp], which a fresh name must not repeat. */
let rec avoid_capture
        : type scope.
            (
              ~beside: list(TyVar.t)=?,
              ~x: TPat.t,
              ~free_in_s: Lazy.t(list(TyVar.t)),
              ~subst: (t, TPat.t, scope) => scope,
              ~free_vars: scope => list(TyVar.t),
              TPat.t,
              scope
            ) =>
            (TPat.t, scope) =
        (~beside=[], ~x, ~free_in_s, ~subst, ~free_vars, tp, body) => {
  let avoid_capture = avoid_capture(~x, ~free_in_s, ~subst, ~free_vars);
  let captures = List.mem(Lazy.force(free_in_s), ~equal=TyVar.equal);
  let (term, rewrap) = IdTagged.unwrap(tp);
  switch (term) {
  | Var(name) when captures(name) =>
    let taken =
      Option.to_list(TPat.tyvar_of_utpat(x))
      @ Lazy.force(free_in_s)
      @ beside
      @ free_vars(body);
    let fresh =
      TyVar.fresh(~taken=List.mem(taken, ~equal=TyVar.equal), name);
    /* The binder keeps its id: renamed, it is still the one written there. */
    (TPat.rename(fresh, tp), subst(Var(fresh) |> temp, tp, body));
  | Parens(inner) =>
    let (inner, body) = avoid_capture(~beside, inner, body);
    ((Parens(inner): TPat.term) |> rewrap, body);
  | Tuple(tps) =>
    /* Each beside the others as they now are: renamed before it, still to
       come after it. */
    let rec each = (~before, tps, body) =>
      switch (tps) {
      | [] => (List.rev(before), body)
      | [tp, ...after] =>
        let beside =
          beside @ List.concat_map(before @ after, ~f=TPat.tyvars_of);
        let (tp, body) = avoid_capture(~beside, tp, body);
        each(~before=[tp, ...before], after, body);
      };
    let (tps, body) = each(~before=[], tps, body);
    ((Tuple(tps): TPat.term) |> rewrap, body);
  | Var(_)
  | Nonrec(_)
  | Param(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => (tp, body)
  };
};

/* A path through a sibling still needs its owner. A sibling bound
   inside an argument, as in f@<{type T; let x:T}>, does not. Keeping
   that argument intact lets an unfolding recognise it in the body. */
let needs_owner = ty => TypWalk.member_depth(ty) > 0;

/* The visits of a pass over a type for which only the number of signatures
   around a part matters: those of each number. So a signature that is shared is
   gone through once for each, however many hold it. */
let visits_by_depth_from = (make: int => TypWalk.visits(t)) => {
  let table = Hashtbl.create((module Int));
  up => Hashtbl.find_or_add(table, up, ~default=() => make(up));
};
let visits_by_depth = () =>
  visits_by_depth_from(_ => TypWalk.visits_keeping(~after=0));

/* [ty], the type of an item of a signature, with [f] of each reference in it to
   a member of that signature, or, by [out] more, of one further out, in its
   place: of its `TypeMember` leaves, those that lead out of all the signatures
   inside [ty]. Pass [after] explicitly so all items use the same visits
   even when there is nothing to do after a projection. */
let map_refs_out =
    (~after: (int, t) => t, ~f: (~out: int, Grammar.member_ref, t) => t)
    : (t => t) => {
  let visits_at = visits_by_depth();
  let rec at_depth = (~up: int): (t => t) => {
    let visits = visits_at(up);
    let rec go = ty =>
      if (!needs_owner(ty)) {
        ty;
      } else {
        map_term(
          ~f_typ=
            (continue, ty) =>
              TypWalk.visit(visits, ty, ()
                /* One object stays one where no reference leads out. */
                =>
                  if (TypWalk.member_depth(ty) <= up) {
                    ty;
                  } else {
                    let ty = map_names(~paths=true, ~f=go, ty);
                    let (term, rewrap) = unwrap_written(ty);
                    switch (term) {
                    | TypeMember(member) =>
                      member.up >= up
                        ? f(~out=member.up - up, member, ty) : ty
                    | Sig(Closed(items)) =>
                      let inside = at_depth(~up=up + 1);
                      Sig(
                        Closed(ClosedSig.map(Sig.map_typ(inside), items)),
                      )
                      |> rewrap;
                    /* A sibling's name closes a tuple entry even when its
                       definition is a hole. As in substitution, keep it
                       closed when replacing the reference by the definition. */
                    | Prod(entries) =>
                      Prod(map_entries(go, entries)) |> rewrap
                    | Sig(Open(_))
                    | Unknown(_)
                    | Atom(_)
                    | DrvQuoteTy(_)
                    | Deferral
                    | Label(_)
                    | Var(_)
                    | Parens(_)
                    | Projector(_)
                    | List(_)
                    | Arrow(_)
                    | Sum(_)
                    | Rec(_)
                    | Poly(_)
                    | TypAbs(_)
                    | TypParamAp(_)
                    | TypTuple(_)
                    | ProdExtension(_) => continue(ty)
                    | Path(_)
                    | ProdProjection(_) => after(up, continue(ty))
                    };
                  }
                ),
          ty,
        );
      };
    go;
  };
  at_depth(~up=0);
};

/* Of the references to members of that signature, and no further. */
let map_member_refs = (~f: (Grammar.member_ref, t) => t): (t => t) =>
  map_refs_out(
    ~after=(_, ty) => ty,
    ~f=(~out, member, ty) => out == 0 ? f(member, ty) : ty,
  );

/* An abstract type can stand directly in this signature (T) or
   behind a module that it binds (B.T). Read the latter as one
   selection, never as a substitution for B's type. */
let map_dependencies_at = (~f) => {
  let rec owner = (~call=false, up, sel, labels) =>
    switch (written_term(sel)) {
    | TypeMember({ up: depth, root: ValueRoot(name) }) when depth >= up =>
      Some((depth - up, call, [name, ...labels]))
    | Path(Select(left, ModuleStep, { term: Label(name), _ })) =>
      owner(~call, up, left, [name, ...labels])
    | Path(Call(fn, arg)) =>
      switch (owner(~call=true, up, fn, labels)) {
      | Some(_) as found => found
      | None => owner(~call=true, up, arg, labels)
      }
    | Prod(entries) =>
      List.find_map(entries, ~f=e =>
        owner(~call, up, TupleEntry.value(e), labels)
      )
    | Path(Instantiate(p, _)) => owner(~call=true, up, p, labels)
    | Parens(p)
    | Projector(_, p)
    | Path(Narrow(p, _)) => owner(~call, up, p, labels)
    | _ => None
    };
  map_refs_out(
    ~f=
      (~out, member, ty) =>
        switch (member.root) {
        | TypeRoot(x) => f(~up=member.up - out, ~out, ~call=false, [x], ty)
        | ValueRoot(_) => ty
        },
    ~after=
      (up, ty) =>
        switch (written_term(ty)) {
        | Path(Select(sel, TypeStep, { term: Label(name), _ })) =>
          switch (owner(up, sel, [name])) {
          | Some((out, call, path)) => f(~up, ~out, ~call, path, ty)
          | None => ty
          }
        | _ => ty
        },
  );
};

let map_dependencies = (~f) =>
  map_dependencies_at(~f=(~up as _, ~out, ~call, path, ty) =>
    f(~out, ~call, path, ty)
  );

/* Read on its own, an item can still depend on the signature that
   contains it. References bound inside a nested signature stay local. */
let find_dependency = (~f, ty) =>
  if (!needs_owner(ty)) {
    None;
  } else {
    let name = ref(None);
    ignore(
      map_dependencies(
        ~f=
          (~out, ~call, path, ty) => {
            Option.iter(f(~out, ~call, path), ~f=x => name := Some(x));
            ty;
          },
        ty,
      ),
    );
    name^;
  };
let dependency =
  find_dependency(~f=(~out as _, ~call, path) =>
    call ? List.last(path) : Some(String.concat(~sep=".", path))
  );

/* [ty], the type of an item of a signature, as it is read inside [by] more
   signatures. */
let further_in = (~by: int): (t => t) =>
  map_refs_out(
    ~after=(_, ty) => ty,
    ~f=
      (~out as _, member, ty) => {
        let (_, rewrap) = unwrap_written(ty);
        TypeMember({
          ...member,
          up: member.up + by,
        })
        |> rewrap;
      },
  );

/* A signature must be closed before substitution reads its members. */
let rec subst = (s: t, x: TPat.t): (t => t) => {
  /* Found once for all the binders of `ty`: `s` can be large, and `ty` can
     bind many names, as an expanded recursive type does. */
  let free_in_s = lazy(mentioned_vars(s));
  let avoid_capture =
    avoid_capture(~x, ~free_in_s, ~subst, ~free_vars=body =>
      mentioned_vars(body)
    );
  /* `x` shadows the binder if it appears anywhere in the binder's
     flattened tyvars list. */
  let binder_shadows_x = (tp2: TPat.t): bool =>
    switch (TPat.tyvar_of_utpat(x)) {
    | Some(name) => List.mem(TPat.tyvars_of(tp2), name, ~equal=TyVar.equal)
    | None => false
    };
  switch (TPat.tyvar_of_utpat(x)) {
  | Some(str) =>
    /* What becomes of a type depends on nothing but the type, so an object in
       many places becomes one, in as many. */
    let visits = TypWalk.visits();
    let made = Known.made();
    let rec go = (ty: t): t =>
      TypWalk.visit(visits, ty, () =>
        switch (IdTagged.called(ty)) {
        | [] => within(ty)
        | [_, ..._]
            when !List.mem(mentioned_vars(ty), str, ~equal=TyVar.equal) => ty
        | [_, ..._] =>
          let ty = map_names(~f=go, ty);
          switch (written_term(ty)) {
          | Var(y) when TyVar.equal(str, y) =>
            also_called(IdTagged.called(ty), s)
          | _ => within(ty)
          };
        }
      )
    and within = (ty: t): t => {
      let (term, rewrap) = unwrap_written(ty);
      switch (term) {
      | Prod(_)
      | Sum(_)
      | Arrow(_)
      | TypParamAp(_)
      | TypTuple(_)
      | ProdExtension(_)
      | Rec(_)
      | Poly(_)
      | TypAbs(_)
      | Sig(Closed(_))
      /* With all that is known of the modules in it. */
      | Path(_) when !List.mem(mentioned_vars(ty), str, ~equal=TyVar.equal) => ty
      | Atom(_)
      | TypeMember(_) => ty
      | Label(name) => Grammar.Label(name) |> rewrap
      | Deferral => ty
      | Unknown(Hole(MultiHole([Typ(ty)]))) =>
        Unknown(Hole(MultiHole([Typ(go(ty))]))) |> rewrap
      | Unknown(prov) => Unknown(prov) |> rewrap
      | Arrow(ty1, ty2) => Arrow(go(ty1), go(ty2)) |> rewrap
      | TypParamAp(ty1, ty2) => TypParamAp(go(ty1), go(ty2)) |> rewrap
      | TypTuple(ts) => TypTuple(List.map(~f=go, ts)) |> rewrap
      | Prod(tys) => Prod(map_entries(go, tys)) |> rewrap
      | Sum(sm) => Sum(ConstructorMap.map_preserving(go, sm)) |> rewrap
      | Poly(tp2, ty) when binder_shadows_x(tp2) => Poly(tp2, ty) |> rewrap
      | Poly(tp2, ty) =>
        let (tp2', ty') = avoid_capture(tp2, ty);
        Poly(tp2', go(ty')) |> rewrap;
      | TypAbs(tp2, ty) when binder_shadows_x(tp2) =>
        TypAbs(tp2, ty) |> rewrap
      | TypAbs(tp2, ty) =>
        let (tp2', ty') = avoid_capture(tp2, ty);
        TypAbs(tp2', go(ty')) |> rewrap;
      | Rec(tp2, ty) when binder_shadows_x(tp2) => Rec(tp2, ty) |> rewrap
      | Rec(tp2, ty) =>
        let (tp2', ty') = avoid_capture(tp2, ty);
        Rec(tp2', go(ty')) |> rewrap;
      | List(ty) => List(go(ty)) |> rewrap
      | Var(y) => TyVar.equal(str, y) ? s : Var(y) |> rewrap
      | Parens(ty) => Parens(go(ty)) |> rewrap
      | Projector(data, ty) => Projector(data, go(ty)) |> rewrap
      | ProdProjection(t, l) => ProdProjection(go(t), l) |> rewrap
      | Path(_) => TypWalk.map_parts(~made, go, ty)
      | ProdExtension(t1, t2) => ProdExtension(go(t1), go(t2)) |> rewrap
      | Sig(Open(_)) => raise(Sig.OpenSignature)
      /* The items bind nothing by name, but a member can be referred to in
         [s], by where it is, which is further out from in here. */
      | Sig(Closed(items)) =>
        let go = needs_owner(s) ? subst(further_in(~by=1, s), x) : go;
        Sig(Closed(ClosedSig.map(Sig.map_typ(go), items))) |> rewrap;
      | DrvQuoteTy(_) => ty
      };
    };
    go;
  | None => Fn.id
  };
};

/* Substitute `args` for the corresponding `binders` of a multi-binder
   form (`TPat.binders_of`) in one step. The lists must have equal length;
   callers check the arity first. */
let subst_many = (args: list(t), binders: list(TPat.t), body: t): t => {
  let names = List.filter_map(~f=TPat.tyvar_of_utpat, binders);
  let subst_all = (binders, body) =>
    List.fold2_exn(args, binders, ~init=body, ~f=(body, arg, binder) =>
      subst(arg, binder, body)
    );
  /* Simultaneous: when an argument mentions one of the binders' names
     (`(typfun a, b -> …)@<b, Int>`), rename the binders apart first so that
     argument is not substituted into again. */
  if (List.exists(
        ~f=
          arg =>
            List.exists(
              ~f=x => List.mem(names, x, ~equal=TyVar.equal),
              mentioned_vars(arg),
            ),
        args,
      )) {
    let taken_base =
      names
      @ List.concat_map(args, ~f=arg => mentioned_vars(arg))
      @ mentioned_vars(body);
    let (_, rev_renamed) =
      List.fold_left(
        binders, ~init=(taken_base, []), ~f=((taken, acc), b: TPat.t) =>
        switch (TPat.tyvar_of_utpat(b)) {
        | Some(x) =>
          let x' =
            TyVar.fresh(~taken=List.mem(taken, ~equal=TyVar.equal), x);
          ([x', ...taken], [TPat.rename(x', b), ...acc]);
        | None => (taken, [b, ...acc])
        }
      );
    let renamed = List.rev(rev_renamed);
    let body =
      List.fold2_exn(binders, renamed, ~init=body, ~f=(body, b, b') =>
        switch (TPat.tyvar_of_utpat(b')) {
        | Some(x') => subst(Var(x') |> temp, b, body)
        | None => body
        }
      );
    subst_all(renamed, body);
  } else {
    subst_all(binders, body);
  };
};

/* Make a module path from a resolved prefix. Its intermediate labels
   all name modules. */
let rec project =
        (~last: Grammar.selection=TypeStep, ty: t, labels: list(string)): t =>
  switch (labels) {
  | [] => ty
  /* `•.m = •`, and a type of it is `?`. */
  | [_, ..._] when Known.is_a_hole(ty) => temp(Unknown(Internal))
  | [name, ...more] =>
    let kind = List.is_empty(more) ? last : Grammar.ModuleStep;
    let step =
      Path(Select(ty, kind, Label.temp(Label(name))))
      |> temp
      |> Grammar.written
      |> IdTagged.checked_selection
      |> Grammar.typ;
    project(~last, step, more);
  };

/* Equality and the join of names pair the same slots. The former
   compares opened types, the latter keeps each relative spelling. */
let corresponding = (others, item) =>
  switch (Sig.member_of_item(item)) {
  | Some(Val(x, ty)) => Some((ty, Sig.find_value(others, x)))
  | Some(TypeManifest(x, ty)) => Some((ty, Sig.find_type_def(others, x)))
  | Some(TypeAbstract(_))
  | None => None
  };

/* A single dot has its sort already. With .. on a signature,
   a concrete type takes precedence over a module's signature.
   The next selection can never change that decision. */
let signature_selection = (kind: option(Grammar.selection), members, name) =>
  switch (kind) {
  | Some(kind) => kind
  | None => Sig.has_type(members, name) ? Grammar.TypeStep : ModuleStep
  };

let member_as_written =
    (~id: option(Id.t)=?, { root, _ }: Grammar.member_ref): t => {
  let name =
    switch (root) {
    | ValueRoot(name)
    | TypeRoot(name) => name
    };
  let ty = Var(TyVar.of_written(name)) |> temp;
  Option.value_map(id, ~default=ty, ~f=id =>
    Grammar.typ(IdTagged.fast_copy(id, Grammar.written(ty)))
  );
};

/* [ty], the type of an item of a signature, with each mention of a member in
   [siblings], given as the name it is bound as and what it is called, made a
   reference to the member by where it is: the type `T` is `this.T`, and the
   path `I.T`, projected from the module `I`, `this.I.T`. Inside a signature in
   [ty] the member is as many signatures further out. */
let rec bind_members =
        (~up=0, ~siblings: Ctx.TyVarMap.t(Grammar.member_root), ()): (t => t) => {
  let mentions_one = ty =>
    List.exists(mentioned_vars(ty), ~f=Ctx.TyVarMap.mem(siblings));
  let visits_at = visits_by_depth();
  let rec at_depth = (~up: int): (t => t) => {
    let visits = visits_at(up);
    let rec go = (ty: t): t =>
      map_term(
        ~f_typ=
          (continue, ty) =>
            TypWalk.visit(visits, ty, ()
              /* One object stays one where no member is mentioned. */
              =>
                if (!mentions_one(ty)) {
                  ty;
                } else {
                  let ty = map_names(~paths=true, ~f=go, ty);
                  let (term, rewrap) = unwrap_written(ty);
                  switch (term) {
                  | Var(x) =>
                    switch (Ctx.TyVarMap.find(siblings, x)) {
                    | Some(root) =>
                      TypeMember({
                        up,
                        root,
                      })
                      |> rewrap
                    | None => ty
                    }
                  | Sig(Closed(items)) =>
                    let inside = at_depth(~up=up + 1);
                    Sig(Closed(ClosedSig.map(Sig.map_typ(inside), items)))
                    |> rewrap;
                  /* Inside the definition of a recursive member, its
                     own name refers to the rec binder at that same site. */
                  | Rec(tp, body) =>
                    switch (TPat.tyvar_of_utpat(tp)) {
                    | Some(x) when Ctx.TyVarMap.mem(siblings, x) =>
                      let close =
                        bind_members(
                          ~up,
                          ~siblings=Ctx.TyVarMap.remove(siblings, x),
                          (),
                        );
                      Rec(tp, close(body)) |> rewrap;
                    | _ => continue(ty)
                    }
                  /* A constructor is no type variable, though map_term walks it as
                     one. */
                  | Sum(sm) =>
                    Sum(ConstructorMap.map_preserving(go, sm)) |> rewrap
                  | Path(_)
                  | ProdProjection(_)
                  | Sig(Open(_))
                  | TypeMember(_)
                  | Unknown(_)
                  | Atom(_)
                  | DrvQuoteTy(_)
                  | Deferral
                  | Label(_)
                  | Parens(_)
                  | List(_)
                  | Projector(_)
                  | Arrow(_)
                  | Prod(_)
                  | Poly(_)
                  | TypAbs(_)
                  | TypParamAp(_)
                  | TypTuple(_)
                  | ProdExtension(_) => continue(ty)
                  };
                }
              ),
        ty,
      );
    go;
  };
  ty => mentions_one(ty) ? at_depth(~up, ty) : ty;
};

let to_member_refs = (~siblings) => bind_members(~siblings, ());

/* An exported value can depend on a module exported alongside it.
   Keep a reference relative to this signature even inside another. */
let bind_paths = (~siblings, ty: t): t =>
  switch (written_term(ty)) {
  | Sig(Closed(items)) =>
    let close = bind_members(~siblings, ());
    with_term(ty, Sig(Closed(ClosedSig.map(Sig.map_typ(close), items))));
  | _ => ty
  };

let of_member_refs =
    (~siblings: Ctx.TyVarMap.t(Grammar.member_root)): (t => t) => {
  let names = Hashtbl.Poly.create();
  Ctx.TyVarMap.iteri(siblings, ~f=(~key as x, ~data as root) =>
    Hashtbl.set(names, ~key=root, ~data=x)
  );
  map_member_refs(~f=({ root, _ }, ty) => {
    let (_, rewrap) = unwrap_written(ty);
    Hashtbl.find(names, root)
    |> Option.value_map(~default=ty, ~f=x => Var(x) |> rewrap);
  });
};

/* Read each member through its owner, or on its own against the closed
   prefix. A signature names types but supplies no module value. */
let leave_signature = (~here) =>
  map_refs_out(
    ~after=(_, t) => t,
    ~f=
      (~out, { up, root }, ty) =>
        if (out > 0) {
          with_term(
            ty,
            TypeMember({
              up: up - 1,
              root,
            }),
          );
        } else {
          here(up, root, ty);
        },
  );

let through = self =>
  leave_signature(~here=(up, root, _) => {
    let self =
      up == 0 || !needs_owner(self) ? self : further_in(~by=up, self);
    switch (root) {
    | ValueRoot(name) => project(~last=ModuleStep, self, [name])
    | TypeRoot(name) => project(self, [name])
    };
  });

let at_args = (fn, args) =>
  List.fold(args, ~init=fn, ~f=(fn, arg) => TypParamAp(fn, arg) |> temp);
