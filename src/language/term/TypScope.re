/* Keep types meaningful as names go out of scope. */

open Util;
open TypSyntax;
open TypSubstitution;
open TypBinding;
open TypHead;
open TypNormal;
open TypSignature;

/* Whether a projection (`m.T`) occurs in [ty], or in the argument of a name
   that it was written by, as in `Tag(m.T)` where `type Tag(a) = Int`. leave_scope runs at the end of
   every scope: for a type that has none, as most do, this saves comparing the
   contexts, which showed in the scaling check. */
let has_projection: t => bool = {
  let anywhere =
    TypWalk.somewhere(~in_names=true, ty =>
      switch (written_term(ty)) {
      | Path(_)
      | ProdProjection(_) => true
      /* No other form is one. */
      | _ => false
      }
    );
  ty =>
    switch (written_term(ty), Grammar.written(ty).annotation.called) {
    /* These leaves have no parts or arguments. A hole can hold a type. */
    | (
        Atom(_) | Unknown(Dynamic | Internal | SynSwitch | Erased(_)) | Var(_) |
        Deferral |
        Label(_),
        Names([]),
      ) =>
      false
    | _ => anywhere(ty)
    };
};

let type_member_name = name =>
  temp(
    TypeMember({
      up: 0,
      root: TypeRoot(name),
    }),
  );

/* [ty] of a signature of its own, `Σ..T` for a T that comes back to itself
   through the module, with `?` for the types that the signature hides. Those that
   an evaluated program keeps still describe a cast. */
let erased_member = (ctx, signature, name, args) => {
  let erased =
    map_term(
      ~f_typ=
        TypWalk.once((continue, ty) =>
          switch (written_term(ty)) {
          | Sig(Closed(items)) =>
            let items =
              Sig.realize(ClosedSig.items(items), ~by=(name, params) =>
                Some(
                  type_function(
                    params,
                    temp(Unknown(Erased(type_member_name(name)))),
                  ),
                )
              );
            continue(
              with_term(ty, Sig(Closed(ClosedSig.of_items(items)))),
            );
          | _ => continue(ty)
          }
        ),
      normalize(ctx, signature),
    );
  let ty = temp(ProdProjection(erased, Label.temp(Label(name))));
  normalize(ctx, at_args(ty, args));
};

/* A path to an abstract type has no binding in the evaluator. Erase
   its entire application. A projection in a display name alone has
   nothing to erase. Keep one object per normal form here too, for as
   long as the same bindings determine what the paths denote. */
let erase_hidden = {
  let by_scope = ObjectTable.create();
  let has_selection =
    TypWalk.somewhere(ty =>
      switch (written_term(ty)) {
      | Path(Select(_, TypeStep, _)) => true
      | _ => false
      }
    );
  (ctx, ty) =>
    switch (written_term(ty)) {
    | Atom(_)
    | Unknown(_)
    | Var(_)
    | Deferral
    | Label(_) => ty
    | _ when !has_selection(ty) => ty
    | _ =>
      let erased =
        ObjectTable.find_or_add(
          by_scope,
          normal_forms_in(ctx),
          ObjectTable.create,
        );
      map_term(
        ~f_typ=
          (continue, t) =>
            !has_selection(t)
              ? t
              : ObjectTable.find_or_add(erased, t, () =>
                  switch (written_term(t)) {
                  | Path(Select(_, TypeStep, _))
                  | TypParamAp(_) =>
                    let (head, args) = head_and_args(t);
                    switch (hidden_path(ctx, head)) {
                    | Some((_, _, arity))
                        when arity > 0 && List.is_empty(args) =>
                      /* A sharing equation can name a whole family.
                         Erase A.T(a) under its binders so both the arity
                         and the selection can be recovered on rechecking. */
                      let names =
                        List.init(arity, ~f=i =>
                          TyVar.at("a" ++ Int.to_string(i), Binder(Id.mk()))
                        );
                      let params =
                        List.map(names, ~f=x => TPat.temp(Var(x)));
                      let slots = List.map(names, ~f=x => temp(Var(x)));
                      let applied =
                        temp(TypParamAp(t, argument_group(slots)));
                      type_function(
                        params,
                        temp(Unknown(Erased(applied))),
                      );
                    | Some(_) => temp(Unknown(Erased(t)))
                    | None =>
                      switch (folded_member(ctx, head)) {
                      | Some((_, signature, name)) =>
                        continue(erased_member(ctx, signature, name, args))
                      | None => continue(t)
                      }
                    };
                  | _ => continue(t)
                  }
                ),
        ty,
      );
    };
};

let sig_module_member_names =
    (~allow_unknown=true, ctx: Ctx.t, items: list(Sig.t)): list(Var.t) => {
  let members = Sig.members(items);
  List.filter(Sig.value_names(members), ~f=name =>
    Option.exists(Sig.find_value(members, name), ~f=ty =>
      switch (written_term(head(ctx, ty))) {
      | Sig(_) => true
      | Unknown(_) => allow_unknown
      | _ => false
      }
    )
  );
};

/* [written_out]: what puts the definition of a name in its place, for those that have
   one to be put in. */
let rec spell_out = (~written_out: TyVar.t => option(t => t), ty: t): t =>
  switch (List.find_map(TypWalk.substitution_vars(ty), ~f=written_out)) {
  | Some(write_out) => spell_out(~written_out, write_out(ty))
  | None => ty
  };

type leaving = {
  typ: t => t,
  known: Known.t => Known.t,
};

/* RULE (the page, §6, let). `let x = e in e′ ⇒ H, x : σ, H′; τ`: what x was lives
   on by a name that nobody can write, which carries its entry `x : σ`. A path is
   written by its first name, so an x that is another thing as well is called by
   that, and leaves no entry. An entry stays while its name is in a type, as it is
   nowhere else. A type that x defines is written out, like an alias that ends,
   but for one that comes back to itself: that stays a member of x.

   [keep]: the members of a module that ends here, which its signature binds. In
   an entry they are named as any other thing that has ended, since no signature
   is around it, and so they are in what is known. */
let leave_scope =
    (~keep: TyVar.t => bool=_ => false, ~inner: Ctx.t, ~outer: Ctx.t, ())
    : leaving => {
  let ended_value = x =>
    Ctx.lookup_var_named(inner, x)
    |> Option.filter(~f=({ id, _ }: Ctx.var_entry) =>
         switch (Ctx.lookup_var_named(outer, x)) {
         | Some(entry) => !Id.equal(entry.id, id)
         | None => true
         }
       );
  let ended_type = x =>
    switch (Ctx.lookup_tvar(outer, x), Ctx.lookup_tvar(inner, x)) {
    | (None, Some(Singleton(def))) => Some(def)
    | (Some(_), _)
    | (None, Some(Abstract | Called(_)) | None) => None
    };
  let is_ended_value = x => Option.is_some(ended_value(x));
  let has_ended = x => is_ended_value(x) || Option.is_some(ended_type(x));
  let changes = ty => List.exists(mentioned_vars(ty), ~f=has_ended);
  /* A member of what has ended, a module or a type. One that is read inside of a
     signature, of a module that this binds, stays as it is. */
  let is_member = (~keep, ty) => {
    let is_root = x =>
      !keep(x)
      && (
        is_ended_value(x)
        || Option.exists(ended_type(x), ~f=definition =>
             Option.is_none(folded(inner, definition))
           )
      );
    switch (written_term(ty)) {
    | Path(Select(_, TypeStep, _))
    | ProdProjection(_) =>
      Option.is_some(TypWalk.find_root(~f=is_root, ty)) && !needs_owner(ty)
    /* No other form names one. */
    | _ => false
    };
  };
  /* [ty] is by first names, which can start at a hidden name. */
  let is_defined = (~keep, ~inner, ty) =>
    (is_member(~keep, ty) || !List.is_empty(TypWalk.hidden_in(ty)))
    && Option.is_none(hidden_path(inner, ty))
    && Option.is_none(folded_member(inner, ty));
  let is_bound = (inner, x) =>
    Option.is_some(Ctx.newest_tvar_or_var(inner, x));
  /* One object for each name, whatever types it is in. */
  let hidden = Hashtbl.Poly.create();
  let first_names = Hashtbl.Poly.create();
  /* A path by its first names, at the front of a type. */
  let rec by_first_names = (~inner, ty: t): t => {
    let with_ = (term): t =>
      Grammar.typ({
        ...Grammar.written(ty),
        term,
      });
    switch (written_term(ty)) {
    | Path(Select(owner, TypeStep, name)) =>
      let owner = canonical_path(inner, owner);
      /* A hole loses the identity of an abstract member. Keep the
         original path to a manifest member until we read its definition. */
      if (Known.is_a_hole(owner)) {
        Option.is_some(member_definition(inner, ty)) ? ty : owner;
      } else {
        with_(Path(Select(owner, TypeStep, name)));
      };
    | ProdProjection(owner, name) =>
      with_(ProdProjection(by_first_names(~inner, owner), name))
    | TypParamAp(fn, arg) =>
      let fn = by_first_names(~inner, fn);
      switch (written_term(fn)) {
      | Unknown(_) => fn
      | _ => with_(TypParamAp(fn, arg))
      };
    /* Nothing else starts with the name of a module. */
    | _ => ty
    };
  };
  /* What was found of each type, and what puts the definition of each name in its place.
     A type that is in many places stays one object: what is known of a module is in
     each that holds the module. */
  let once = () => (TypWalk.visits(), Hashtbl.Poly.create());
  let in_entries = once();
  let entries = ObjectTable.create();
  let known_in_entries = Known.made();
  /* [bound]: the type variables that binders around [ty] have, which are so in
     [inner] too. Where `type Q = {type F = S(Q)..F}` ends together with S, `Q` is
     a name of the variable below `rec Q -> …`, and no longer that type. */
  let rec leave = (~keep, ~bound, ~inner, (visits, substs) as found, ty) => {
    let go = leave(~keep, ~bound, ~inner, found);
    let shadows = tp => List.exists(TPat.tyvars_of(tp), ~f=is_bound(inner));
    let below = tp => {
      let names = TPat.tyvars_of(tp);
      leave(
        ~keep=x => keep(x) || List.mem(names, x, ~equal=TyVar.equal),
        ~bound=names @ bound,
        ~inner=bind_binders(inner, TPat.binders_of(tp)),
        once(),
      );
    };
    /* Whether a type variable is in it that a binder around it has. */
    let is_open = ty =>
      List.exists(mentioned_vars(ty), ~f=x =>
        List.mem(bound, x, ~equal=TyVar.equal) || !is_bound(inner, x)
      );
    let one = (continue, ty) => {
      /* A simple alias ends with its name. A call can keep its spelling
         by replacing just the names that end, including in its views. */
      let ends = x => !keep(x) && has_ended(x);
      /* RULE. What has ended is called only by what does not end here. A module that
         ends can hold it: with `module Q = {module R = …; let r = p(R.q)}`, what is
         known of Q has `p(R.q)` for an R that has ended, and to call that `Q.R` where
         Q ends asks what is known of Q again. */
      let place_of = h =>
        List.find(places_in_scope(inner, h), ~f=place =>
          !List.exists(free_vars(place), ~f=ends)
        );
      let spelled = name =>
        has_arguments_or_view(name) && changes(name)
          ? spell_path(~at=inner, ~resolve=ends, ~place_of, inner, name)
          : name;
      let ty =
        map_names(
          ~paths=true,
          ~keep=
            (name, _) =>
              has_arguments_or_view(name)
              || !List.exists(free_vars(name), ~f=ends),
          ~f=name => go(spelled(name)),
          ty,
        );
      let written_out = (ty, definition) =>
        fast_equal(definition, ty) ? continue(ty) : go(definition);
      switch (written_term(ty)) {
      | Var(x) =>
        switch (ended_value(x)) {
        | Some({ id, known: { at: Some(_), _ }, _ }) =>
          go(
            /* It can be called by a view of x, as `(x : S)`. That ends with x, and
               would lead back here. */
            Hashtbl.find_or_add(first_names, id, ~default=() =>
              map_names(
                ~paths=true,
                ~keep=
                  (name, _) =>
                    !
                      List.mem(
                        free_vars(spelled(name)),
                        x,
                        ~equal=TyVar.equal,
                      ),
                ~f=Fn.id,
                canonical_path(inner, ty),
              )
            ),
          )
        | Some(entry) => keep(x) ? ty : by_hidden_name(entry)
        | None => ty
        }
      | Path(Select(_, TypeStep, _))
      | ProdProjection(_)
      | TypParamAp(_) when is_member(~keep, fst(head_and_args(ty))) =>
        let ty = by_first_names(~inner, ty);
        let (front, args) = head_and_args(ty);
        let in_scope = hidden_in_scope(outer, ty);
        if (Known.is_a_hole(ty)) {
          /* It is called by its path, whose names can end too. */
          go(ty);
        } else if (!is_defined(~keep, ~inner, front)) {
          continue(ty);
        } else if (List.is_empty(TypWalk.hidden_in(in_scope))
                   && !changes(in_scope)) {
          /* A thing that has a name outside is called by it there. */
          in_scope;
        } else if (List.is_empty(args)) {
          let it = head(inner, ty);
          let definition = path_definition(inner, ty);
          switch (
            written_term(it),
            written_term(definition),
            folded(inner, ty),
          ) {
          /* It is asked of a variable, as `S(Q)..J..F` is in `rec Q -> …` for
             `type S(a) = {module J : a; …}`: it is what the
             last call asks, `Q..F`, and not `?`. */
          | (Unknown(_), _, _) when is_open(ty) =>
            written_out(
              ty,
              Option.value(List.last(calls(inner, ty)), ~default=ty),
            )
          /* What comes back to itself by names alone is `?` (§3), and has no
             definition that ends. */
          | (Unknown(_), _, _) => written_out(ty, it)
          | (_, Rec(_), _)
          | (_, _, None) => written_out(ty, definition)
          /* RULE (the page, §2, showing). The first call that comes back to itself
             stays, and what it takes an entry of is written out with it. With
             `type S(a) = {module J : a; type F = [S(a)..J..F]}` and
             `type Q = {type F = S(Q)..F}`, `S(Q)..J..F` is `Q..F`, which is
             `S(Q)..F`, a list of the first again. */
          | (_, _, Some(call)) => written_out(ty, call)
          };
        } else {
          written_out(ty, folded_head(inner, ty));
        };
      | Prod(entries) => with_term(ty, Prod(map_entries(go, entries)))
      /* A name that is bound here is no name of [inner], as the `B` below `rec B -> …`,
         which is what `type B = (A, [B])` stands for where `A` ends. */
      | Rec(tp, body) when shadows(tp) =>
        with_term(ty, Rec(tp, below(tp, body)))
      | Poly(tp, body) when shadows(tp) =>
        with_term(ty, Poly(tp, below(tp, body)))
      | TypAbs(tp, body) when shadows(tp) =>
        with_term(ty, TypAbs(tp, below(tp, body)))
      /* It is an entry, wherever it is written. */
      | Path(Hidden({ name, thing, typ, known })) =>
        ObjectTable.find_or_add(entries, ty, (): t =>
          with_term(
            ty,
            Path(
              Hidden({
                name,
                thing,
                typ: in_an_entry(typ),
                known: in_what_is_known(known),
              }),
            ),
          )
        )
      | _ => continue(ty)
      };
    };
    map_term(
      ~f_typ=
        (continue, ty) =>
          !changes(ty)
            ? ty : TypWalk.visit(visits, ty, () => one(continue, ty)),
      ty,
    )
    |> spell_out(~written_out=x =>
         keep(x)
           ? None
           : Option.map(ended_type(x), ~f=definition =>
               Hashtbl.find_or_add(substs, x, ~default=() =>
                 subst(go(definition), Var(x) |> TPat.fresh)
               )
             )
       );
  }
  and by_hidden_name = ({ name, id, typ, known, _ }: Ctx.var_entry) =>
    Hashtbl.find_or_add(
      hidden,
      id,
      ~default=() => {
        let name =
          Option.is_some(TyVar.site(name))
            ? name : TyVar.at(TyVar.written(name), Binder(id));
        temp(
          Path(
            Hidden({
              name,
              thing: One(name),
              typ: in_an_entry(typ),
              known: in_what_is_known(known),
            }),
          ),
        );
      },
    )
  and in_an_entry = ty =>
    leave(~keep=_ => false, ~bound=[], ~inner, in_entries, ty)
  and in_what_is_known = known =>
    Known.map(
      known,
      ~through=
        parts =>
          List.exists(TypWalk.mentioned_vars_in_parts(parts), ~f=has_ended),
      ~made=known_in_entries,
      ~f=
        path =>
          Some(
            changes(path) ? in_an_entry(canonical_path(inner, path)) : path,
          ),
    );
  {
    typ: leave(~keep, ~bound=[], ~inner, once()),
    known: in_what_is_known,
  };
};
