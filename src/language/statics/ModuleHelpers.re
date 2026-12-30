/* Helpers for checking a module body (Statics' `Module` arm): what a
   signature expects of its items, what the body exports, and how the two
   compare. Signature types are closed (TypeDecl.close). */

/* Only a checked module selection extends a path. A dot through a tuple
   can yield another module, but its fields do not name submodules. */
let is_module_dot = (m, id) =>
  switch (StaticsBase.Map.lookup_exp(id, m)) {
  | Some({ cls: Exp(ModuleProjection), _ }) => true
  | _ => false
  };

/* [cls]: that of [e], as [m] does not have it while [e] is being checked. */
let path_of = (~cls=?, ctx, m, e) => {
  let is_module_dot = (dot: Exp.t) =>
    switch ((cls: option(Cls.t))) {
    | Some(cls) when phys_equal(dot, e) =>
      Poly.(cls == Cls.Exp(ModuleProjection))
    | Some(_)
    | None => is_module_dot(m, Exp.rep_id(dot))
    };
  open Util.OptUtil.Syntax;
  /* The checker has closed the written type argument. The elaboration
     can already have erased some of its hidden members. */
  let read = t =>
    /* Elaborated arguments share a temporary id. An entry under it
       can belong to some other argument or even the implementation. */
    switch (StaticsBase.Map.lookup_typ(Typ.rep_id(t), m)) {
    | Some(info) when !IdTagged.is_temp(t) => info.ty
    | _ => TypeDecl.close(ctx, Typ.resolve_vars(ctx, t))
    };
  let rec go = (e: Exp.t): option(Typ.t) =>
    switch (e.term) {
    | Parens(e)
    | Projector(_, e) => go(e)
    /* Capitalized names can refer to variables or constructors. */
    | Var(x)
    | Constructor(x, None) =>
      switch (Ctx.lookup_value(ctx, x)) {
      | Some(Variable(v)) => Some(Typ.temp(Var(v.name)))
      | Some(Constructor(_))
      | None => None
      }
    | Dot(left, label) when is_module_dot(e) =>
      let* prefix = go(left);
      let+ name = Label.name(label);
      Typ.project(~last=ModuleStep, prefix, [name]);
    | Atom(written) =>
      /* The parameter or a [use] may have decided its numeric kind. */
      let a =
        switch (StaticsBase.Map.lookup_exp(Exp.rep_id(e), m)) {
        | Some({ elab_term: { term: Atom(value), _ }, _ })
            when !IdTagged.is_temp(e) => value
        | _ => written
        };
      Some(Typ.temp(Path(Literal(a))));
    | Ap(_, f, x) =>
      let* fn = go(f);
      let+ arg = go(x);
      Typ.temp(Path(Call(fn, arg)));
    | TypAp(f, t) =>
      let+ fn = go(f);
      Typ.temp(Path(Instantiate(fn, read(t))));
    | Asc(x, t) =>
      let ty = read(t);
      if (Typ.hides_members(ctx, ty)) {
        None;
      } else {
        let+ p = go(x);
        Typ.value_view(ctx, p, ty);
      };
    | _ => None
    };
  go(e);
};

/* Check calls with the expression rule. Keep every occurrence id, so
   a mismatch belongs to the argument, including inside a nested call.
   A seal creates a new owner, even if the sealed module has a name. */
let as_expression = (ctx, path: Typ.t) => {
  let dots = ref([]);
  let dot = p => dots := [p, ...dots^];
  let view = t => !Typ.hides_members(ctx, TypeDecl.close(ctx, t));
  /* After a module has stepped, an earlier item binds a path root
     only. Make it available to the expression checker just for this
     path, including a call's argument as well as its function. */
  let in_path = ref(ctx);
  let root = x => {
    let written = TyVar.written(x);
    switch (TyVar.site(x)) {
    | Some(PathRoot(id)) =>
      Option.iter(Ctx.lookup_var_named(ctx, x), ~f=v =>
        in_path :=
          Ctx.extend(
            in_path^,
            VarEntry({
              ...v,
              name: TyVar.at(written, Binder(id)),
              stands_for: Some(Typ.temp(Var(x))),
            }),
          )
      )
    | _ => ()
    };
    written;
  };
  Result.map(TypWalk.as_expression(~root, ~dot, ~view, path), ~f=e =>
    (
      in_path^,
      e,
      m => List.find(dots^, ~f=t => !is_module_dot(m, Typ.rep_id(t))),
    )
  );
};

let root_co_ctx = (ctx: Ctx.t, ~id: Id.t, x: TyVar.t): CoCtx.t =>
  switch (Ctx.lookup_var_named(ctx, x)) {
  | Some({ name, _ })
      when Option.is_some(Ctx.lookup_var(ctx, TyVar.written(name))) =>
    CoCtx.singleton(TyVar.written(x), id, Unknown(Internal) |> Typ.temp)
  | Some(_)
  | None => CoCtx.empty
  };

/* Visit items from the right, and names within an item from the left.
   Each label is exported once. Keep the binder alongside its label so
   rechecking after substitution uses exactly the same exports. */
type exported = {
  values: list((Var.t, Var.t)),
  type_: option(Var.t),
};

let exported_names = (items: list(Mod.t)) => {
  module Index = Stdlib.Hashtbl;
  let seen = Index.create(List.length(items));
  let first = key =>
    if (Index.mem(seen, key)) {
      false;
    } else {
      Index.add(seen, key, ());
      true;
    };
  List.fold_right(
    items,
    ~init=[],
    ~f=(item: Mod.t, rest) => {
      let values =
        List.filter_map(
          Mod.bound_names(item),
          ~f=name => {
            let label = Mod.label(item, name);
            Option.some_if(first(Grammar.ValueRoot(label)), (name, label));
          },
        );
      let type_ =
        switch (item.term) {
        | ModType(tpat, _) =>
          TPat.head_name_of(tpat)
          |> Option.map(~f=TyVar.written)
          |> Option.filter(~f=name => first(Grammar.TypeRoot(name)))
        | _ => None
        };
      [
        (
          item,
          {
            values,
            type_,
          },
        ),
        ...rest,
      ];
    },
  );
};

/* An expectation on a binder pattern and the names it holds to it. */
type pat_expectation = {
  ty: Typ.t,
  names: list(Var.t),
};

/* Expectations on one component, met in order. One that does not meet the
   expectation so far is dropped with its names. Its members are
   checked separately at the binders. */
let meet_expectations =
    (~ctx: Ctx.t, es: list(option(pat_expectation)))
    : option(pat_expectation) =>
  List.fold_left(
    ~f=
      (acc, e) =>
        switch (acc, e) {
        | (None, e) => e
        | (acc, None) => acc
        | (Some(acc), Some(e)) =>
          switch (Typ.meet(ctx, acc.ty, e.ty)) {
          | Some(ty) =>
            Some({
              ty,
              names: acc.names @ e.names,
            })
          | None => Some(acc)
          }
        },
    ~init=None,
    es,
  );

let rec annotated_names = (pat: Pat.t): list(Var.t) =>
  switch (pat.term) {
  | Asc(p, _) => Pat.bound_vars(p)
  | Parens(p)
  | Projector(_, p) => annotated_names(p)
  | Tuple(ps) =>
    List.concat_map(ps, ~f=p => annotated_names(TupleEntry.value(p)))
  /* As in expected_pat_type, the others are checked at their names. */
  | Var(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | ListLit(_)
  | Constructor(_)
  | Cons(_)
  | Ap(_)
  | Qualified(_)
  | LabelLit(_)
  | TypeParams(_) => []
  };

/* The expectation on a binder pattern, assembled from the signature's
   expectations on the names it binds: none when it binds none of them. A
   component the signature says nothing about is left to synthesis. */
let rec expected_pat_type =
        (~ctx: Ctx.t, expected: list(Sig.member), pat: Pat.t)
        : option(pat_expectation) => {
  let go = expected_pat_type(~ctx, expected);
  let list_of = (e: pat_expectation) => {
    ...e,
    ty: List(e.ty) |> Typ.temp,
  };
  switch (pat.term) {
  | Var(x) =>
    Sig.find_value(expected, x)
    |> Option.map(~f=ty =>
         {
           ty,
           names: [x],
         }
       )
  | Asc(p, _)
  | Parens(p)
  | Projector(_, p) => go(p)
  | Tuple(ps) =>
    let es = List.map(~f=p => go(TupleEntry.value(p)), ps);
    List.exists(~f=Option.is_some, es)
      ? Some({
          ty:
            Prod(
              List.map2_exn(
                ps,
                es,
                ~f=(p, e): TupleEntry.t(Typ.t) => {
                  let ty =
                    Option.value_map(
                      e,
                      ~default=Unknown(SynSwitch) |> Typ.temp,
                      ~f=(e: pat_expectation) =>
                      e.ty
                    );
                  switch (p) {
                  | Labeled(_, l, _) =>
                    Labeled(IdTagged.IdTag.temp(), Label.for_type(l), ty)
                  /* The signature fixes the member's type, but a variable
                     without a label can still take the definition's. */
                  | Unlabeled(p) when Option.is_some(Pat.is_var(p)) =>
                    let id =
                      Id.derive_implicit(~salt="open-label", Pat.rep_id(p));
                    let label =
                      IdTagged.mk_internal([id], EmptyHole: Label.term);
                    Labeled(IdTagged.IdTag.temp(), label, ty);
                  | Unlabeled(_) => Unlabeled(ty)
                  };
                },
              ),
            )
            |> Typ.temp,
          names:
            List.concat_map(
              ~f=
                Option.value_map(~default=[], ~f=(e: pat_expectation) =>
                  e.names
                ),
              es,
            ),
        })
      : None;
  | Cons(p1, p2) =>
    meet_expectations(~ctx, [Option.map(~f=list_of, go(p1)), go(p2)])
  | ListLit(ps) =>
    meet_expectations(
      ~ctx,
      List.map(~f=p => Option.map(~f=list_of, go(p)), ps),
    )
  | TypeParams(_)
  | Ap(_, _)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | Qualified(_)
  | Constructor(_)
  | LabelLit(_) => None
  };
};

/* The analyzed signature's items the module does not define. */
let missing_items =
    (~ana_items: list(Sig.t), have: list(Sig.t)): list(Sig.t) => {
  let have = Sig.members(have);
  ana_items
  |> List.filter(~f=item =>
       switch (Sig.member_of_item(item)) {
       | Some(Val(x, _)) => Option.is_none(Sig.find_value(have, x))
       | Some(TypeManifest(t, _) | TypeAbstract(t, _)) =>
         !Sig.has_type(have, t)
       | None => false
       }
     );
};

/* A signature leaves the members that it declares or a hole can
   declare. Read an item on its own if it mentions a member left out
   or one of [narrowed]. */
let left_in =
    (~ctx, ~want, ~keeps: Sig.holes, ~narrowed, have: list(Sig.t))
    : list(Sig.t) => {
  let declared = m => Sig.covers_member(keeps, m) || Sig.contains(want, m);
  let stays = ({ root, _ }: Grammar.member_ref) =>
    switch (root) {
    | TypeRoot(t) => keeps.types || Sig.has_type(want, t)
    | ValueRoot(x) =>
      (keeps.values || Option.is_some(Sig.find_value(want, x)))
      && !Map.mem(narrowed, x)
    };
  let mentions_only_what_stays = item => {
    let only = ref(true);
    ignore(
      Sig.map_typ(
        Typ.map_member_refs(~f=(member, ty) => {
          only := only^ && stays(member);
          ty;
        }),
        item,
      ),
    );
    only^;
  };
  List.map2_exn(
    have,
    Typ.resolved_items(~ctx, Closed(ClosedSig.of_items(have))),
    ~f=(item, read) =>
    mentions_only_what_stays(item) ? item : read
  )
  |> List.filter(~f=item =>
       Option.exists(Sig.member_of_item(item), ~f=declared)
     );
};

/* Narrowing and the cast that implements it follow the same finite
   signature. Leave recursive references folded in its members. */
let sig_inside = (ctx, ty) =>
  switch (Typ.weak_head_normalize(ctx, ty).term) {
  | Sig(s) => Some(s)
  | _ => None
  };

/* A sibling can ask for a particular owner at a finite depth even
   when neither side has written the intervening declarations.
   In {module M:R; let x:M.Next.Next.I.T}, keep those four selections
   along with M's signature. */
let selections = {
  let seen = ObjectTable.create();
  let read = members => {
    let paths = Hashtbl.create((module String));
    let visit =
      Typ.map_dependencies(~f=(~out, ~call, path, ty) => {
        switch (path) {
        | [x, ...tail] when out == 0 && !call && !List.is_empty(tail) =>
          Hashtbl.add_multi(paths, ~key=x, ~data=tail)
        | _ => ()
        };
        ty;
      });
    List.iter(members, ~f=(member: Sig.member) =>
      switch (member) {
      | Val(_, ty)
      | TypeManifest(_, ty) => ignore(visit(ty))
      | TypeAbstract(_) => ()
      }
    );
    paths;
  };
  (members, x) =>
    switch (members) {
    | [] => []
    | _ =>
      Hashtbl.find_multi(
        ObjectTable.find_or_add(seen, members, () => read(members)),
        x,
      )
    };
};
let through_member = (members, paths, x) =>
  List.filter_map(
    paths,
    ~f=
      fun
      | [root, ...tail] when String.equal(root, x) && !List.is_empty(tail) =>
        Some(tail)
      | _ => None,
  )
  @ selections(members, x);

/* A representation can stand for an abstract type only at the
   declared arity, even if no other declaration mentions it. */
let realize =
    (~owner=?, ~against=?, ~paths=[], ~argument=false, ctx, items, by) => {
  let visits = TypWalk.visits();
  let rec fill = (~owner=?, ~opened=[], ~against, ~paths, items, by) => {
    let items =
      Sig.realize(items, ~by=(name, params) =>
        switch (Sig.lookup(~owner?, by, TypeRoot(name))) {
        | Manifest(def)
            when
              TypKind.consistent(
                Sig.hidden_kind(params),
                Kinding.kind_of_typ(ctx, def),
              ) =>
          Some(def)
        | Abstract(Some(path), label, actual)
            when List.length(params) == List.length(actual) =>
          /* A path used as an argument can witness a sharing equation.
             Other members must still meet the abstract declarations in
             the parameter. Only a seal may give those a new identity. */
          switch (argument, Sig.lookup(against, TypeRoot(name))) {
          | (true, Abstract(_) | Missing) => None
          | _ => Some(Typ.project(path, [label]))
          }
        | Missing
        | Manifest(_)
        | Abstract(_) => None
        }
      );
    /* The same check inside a submodule can supply a definition
       mentioned by one of the enclosing signature's members. */
    let members = Typ.sig_members(~ctx, Closed(ClosedSig.of_items(items)));
    let nested = (member: Sig.member) =>
      switch (member) {
      | Val(_, ty) => Typ.hides_members(ctx, ty)
      | _ => false
      };
    !List.exists(members, ~f=nested)
      ? items
      : Sig.map_values(
          items,
          ~f=(x, _) => {
            open Util.OptUtil.Syntax;
            let* ty = Sig.find_value(members, x);
            let* () = Option.some_if(Typ.hides_members(ctx, ty), ());
            let* supplied = Sig.find_value(by, x);
            /* The written counterpart can be finite even when this
               declaration is an instance of the very same family.
               Follow explicit children as far as written. Only fold
               an unrequested recursive reference. */
            let requested = Sig.find_value(against, x);
            let is_written_out =
              Option.exists(requested, ~f=ty =>
                Option.is_some(sig_inside(ctx, ty))
              );
            let paths = through_member(against, paths, x);
            let* opened =
              /* Of a name for one, as Id(R) is for R, only its head shows it. */
              switch (Typ.recursive_head(Typ.weak_head_normalize(ctx, ty))) {
              | Some(head) when List.mem(opened, head, ~equal=Typ.fast_equal) =>
                Option.some_if(
                  is_written_out || !List.is_empty(paths),
                  opened,
                )
              | Some(head) => Some([head, ...opened])
              | None => Some(opened)
              };
            TypWalk.visit_pair(
              visits,
              ty,
              supplied,
              () => {
                let* signature = Typ.head_sig(ctx, ty);
                let+ own = Typ.head_sig(ctx, supplied);
                let owner =
                  Option.map(owner, ~f=p =>
                    Typ.project(~last=ModuleStep, p, [x])
                  );
                let items = Sig.items(signature);
                let inner =
                  Unfolding.one_more(
                    ~otherwise=() => items,
                    () =>
                      fill(
                        ~owner?,
                        ~opened,
                        ~paths,
                        ~against=
                          Option.bind(requested, ~f=Typ.head_sig(ctx))
                          |> Option.value_map(~default=[], ~f=s =>
                               Typ.sig_members(~ctx, s)
                             ),
                        items,
                        Typ.sig_members(~ctx, own),
                      ),
                  );
                Typ.temp(Sig(Closed(ClosedSig.of_items(inner))));
              },
            );
          },
        );
  };
  fill(
    ~owner?,
    ~paths,
    ~against=Option.value(against, ~default=by),
    items,
    by,
  );
};
let realized = (ctx, items, ~by) => realize(ctx, items, by);

/* A module can supply its own abstract members by name. This
   witnesses sharing without changing the set of members or revealing
   any definition. Also used before an explicit narrowing. */
let named_items = (~against, ~paths=[], ~argument=false, ctx, path, items) =>
  realize(
    ~argument,
    ~against,
    ~paths,
    ~owner=path,
    ctx,
    items,
    Typ.sig_members(~ctx, Closed(ClosedSig.of_items(items))),
  );

let named_type = (~ana, ~paths=[], ~argument=false, ctx, path, ty) =>
  switch (Typ.head_sig(ctx, ty)) {
  | Some(s) when Typ.hides_members(ctx, Typ.temp(Sig(s))) =>
    let against =
      Option.value_map(Typ.head_sig(ctx, ana), ~default=[], ~f=s =>
        Typ.sig_members(~ctx, s)
      );
    let items =
      named_items(~against, ~paths, ~argument, ctx, path, Sig.items(s));
    Typ.temp(Sig(Closed(ClosedSig.of_items(items))));
  | _ => ty
  };

let named_member = (ctx, ~expected, ~label, path, ty) => {
  let members = Sig.members(expected);
  switch (Sig.find_value(members, label)) {
  | Some(ana) when Typ.hides_members(ctx, ana) =>
    named_type(
      ~ana,
      ~paths=through_member(members, [], label),
      ctx,
      path,
      ty,
    )
  | _ => ty
  };
};
let argument_type = (~cls, ctx, m, e, ~ana, ty) =>
  Typ.hides_members(ctx, ty) && Typ.is_module(ctx, ana)
    ? Option.map(path_of(~cls, ctx, m, e), ~f=path =>
        named_type(~ana, ~argument=true, ctx, path, ty)
      )
    : None;

let narrowed =
    (
      ~self=?,
      ~is_inside=false,
      ~holes=Sig.no_holes,
      ctx: Ctx.t,
      ~ana: Typ.t,
      ty: Typ.t,
    )
    : Typ.t => {
  /* Inside, a recursive type is not unfolded, so this ends. */
  let rec go = (~self=?, ~holes=Sig.no_holes, ~sig_of, ana, ty) =>
    switch (sig_of(ana), sig_of(ty)) {
    | (Some(ana_sig), Some(ty_sig)) =>
      let written = ClosedSig.items(Sig.closed(ana_sig));
      let source = ClosedSig.items(Sig.closed(ty_sig));
      let signature = items => Grammar.Closed(ClosedSig.of_items(items));
      /* A named module can implement a manifest sharing equation
         using its own abstract member. This opens no definition. */
      let ty_items =
        switch (self) {
        | Some(path) =>
          named_items(
            ~against=Typ.sig_members(~ctx, ana_sig),
            ctx,
            path,
            source,
          )
        | None when Option.is_some(ClosedSig.guard(Sig.closed(ty_sig))) =>
          /* Once substitution replaces the path with its sealed module,
             the sharing equation in the cast is erased. An explicit ?
             or a concrete definition cannot be that witness. */
          let expected = Typ.sig_members(~ctx, ana_sig);
          Sig.realize(source, ~by=(name, params) =>
            switch (Sig.lookup(expected, TypeRoot(name))) {
            | Manifest({ term: Unknown(Erased(_)), _ } as ty)
                when List.is_empty(params) =>
              Some(ty)
            | Manifest(
                { term: TypAbs(p, { term: Unknown(Erased(_)), _ }), _ } as ty,
              )
                when List.length(TPat.binders_of(p)) == List.length(params) =>
              Some(ty)
            | _ => None
            }
          );
        | None => source
        };
      let own = Typ.sig_members(~ctx, signature(ty_items));
      let filled = realized(ctx, written, ~by=own);
      let ana_items = Typ.resolved_items(~ctx, signature(filled));
      let expected = Sig.members(ana_items);
      let narrowed =
        List.filter_map(own, ~f=(m: Sig.member) =>
          switch (m) {
          | Val(x, ty) =>
            Sig.find_value(expected, x)
            |> Option.filter(~f=ana => !Typ.is_consistent(ctx, ana, ty))
            |> Option.map(~f=ana => {
                 let self =
                   Option.map(self, ~f=p =>
                     Typ.project(~last=ModuleStep, p, [x])
                   );
                 let inner =
                   Unfolding.one_more(
                     ~otherwise=() => ty,
                     () => go(~self?, ~sig_of=sig_inside(ctx), ana, ty),
                   );
                 (x, inner);
               })
          | TypeAbstract(_)
          | TypeManifest(_) => None
          }
        );
      let narrowed =
        List.fold_right(
          narrowed, ~init=String.Map.empty, ~f=((name, ty), seen) =>
          Map.set(seen, ~key=name, ~data=ty)
        );
      /* A written module's own holes aren't among its named members.
         A cast dropping other members must still carry those holes. */
      let source = Sig.holes(~init=holes, ty_items);
      let keeps = Sig.holes(ana_items);
      let listed =
        left_in(~ctx, ~want=expected, ~keeps, ~narrowed, ty_items)
        @ Sig.common_holes(keeps, source);
      /* A hole left in the source signature still stands for missing
         members of its kind. For one that is lost, assume them now. */
      let assumed =
        Sig.equal_holes(source, Sig.no_holes)
          ? listed
          : listed
            @ List.filter(missing_items(~ana_items, listed), ~f=item =>
                Sig.covers(holes, item)
                || !Sig.covers(keeps, item)
                && Sig.covers(source, item)
              );
      let items =
        Sig.map_values(assumed, ~f=(x, _) => Map.find(narrowed, x));
      let kept = Typ.temp(Sig(signature(items)));
      /* Publish the original signature only after the entire check at
         the implementation's definitions, including manifest siblings. */
      !phys_equal(written, filled)
      && Typ.is_consistent(ctx, Typ.temp(Sig(signature(filled))), kept)
        ? ana : kept;
    | (None, _)
    | (_, None) => ty
    };
  go(
    ~self?,
    ~holes,
    ~sig_of=is_inside ? sig_inside(ctx) : Typ.head_sig(ctx),
    ana,
    ty,
  );
};
let at_written_signature =
    (~self=?, ~is_inside=?, ~holes=?, ctx: Ctx.t, ~ana: Typ.t, ty: Typ.t)
    : option(Typ.t) => {
  let kept = narrowed(~self?, ~is_inside?, ~holes?, ctx, ~ana, ty);
  Typ.is_consistent(ctx, ana, kept) ? Some(kept) : None;
};

let leave_out = (ctx: Ctx.t, ~kept: Typ.t, d: Exp.t, ty: Typ.t): Exp.t => {
  let rec cast = (~sig_of, ~kept, ty) =>
    switch (sig_of(kept), sig_of(ty)) {
    | (Some(kept), Some(s)) =>
      let own = Typ.sig_members(~ctx, s);
      let unchanged = ref([]);
      let items =
        Typ.resolved_items(~ctx, kept)
        |> Sig.map_values(~f=(x, kept) =>
             switch (Sig.find_value(own, x)) {
             | Some(ty) when !Typ.fast_equal(kept, ty) =>
               Some(
                 Unfolding.one_more(
                   ~otherwise=() => kept,
                   () => cast(~sig_of=sig_inside(ctx), ~kept, ty),
                 ),
               )
             | Some(ty)
                 when
                   StaticsBase.holds_of_definitions(
                     ctx,
                     ~holds=Typ.knows_a_module,
                     ty,
                   ) =>
               unchanged := [x, ...unchanged^];
               None;
             | Some(_)
             /* assumed for a hole */
             | None => None
             }
           );
      Sig(Closed(ClosedSig.keeping(~unchanged=unchanged^, items)))
      |> Typ.temp;
    | (None, _)
    | (_, None) => kept
    };
  StaticsBase.ascribe(
    ctx,
    Some(cast(~sig_of=Typ.head_sig(ctx), ~kept, ty)),
    d,
    ty,
  );
};

/* The module's type under the signature it is checked against: each
   member [checked] against the signature on its item at the type
   [expected] gives it where the two disagree, that disagreement having
   been reported there; any other member at its own type, so the module as
   a whole reports the disagreement. The types are compared as read on their
   own. */
let sealed =
    (
      ~ctx: Ctx.t,
      ~expected: list(Sig.member),
      ~checked: list(Var.t),
      ~mismatched_types: list(Var.t),
      have: list(Sig.t),
    )
    : list(Sig.t) => {
  let checked = String.Set.of_list(checked);
  let mismatched_types = String.Set.of_list(mismatched_types);
  List.map2_exn(
    have,
    Typ.resolved_items(~ctx, Closed(ClosedSig.of_items(have))),
    ~f=(item, read) =>
    switch (Sig.member_of_item(read)) {
    | Some(Val(x, ty)) when Set.mem(checked, x) =>
      switch (Sig.find_value(expected, x)) {
      | Some(expected) =>
        /* An outer module may still need the parts that agree to decide
           whether this member fits either definition of an outer type. */
        let fixed = StaticsBase.refined_where_consistent(ctx, ty, expected);
        Typ.fast_equal(fixed, ty) ? item : Sig.map_typ(_ => fixed, item);
      | None => item
      }
    | Some(TypeManifest(name, _)) when Set.mem(mismatched_types, name) =>
      switch (Sig.lookup(expected, TypeRoot(name))) {
      | Manifest(expected) => Sig.map_typ(_ => expected, item)
      | Abstract(_, _, params) =>
        /* A wrong kind has already been marked at the definition.
           Check the other members at the required arity. */
        Sig.map_typ(
          _ => Typ.type_function(params, Typ.temp(Unknown(Internal))),
          item,
        )
      | Missing => item
      }
    | Some(Val(_) | TypeManifest(_) | TypeAbstract(_))
    | None => item
    }
  );
};

/* When a module inside a module disagrees with its signature, its
   definition and its signature with that member left unknown must
   both make it to the enclosing binder. They pass through the same
   scopes and containers as the result of the expression. */
let map_dispute = (d, ~f) =>
  Option.map(d, ~f=((actual, later)) => (f(actual), f(later)));

let both = (parts, make) => {
  let (a, b) = List.unzip(parts);
  (make(a), make(b));
};

let tuple_disputes = (es, vs, ~of_entry) =>
  if (List.exists(vs, ~f=v => Option.is_some(of_entry(v)))) {
    let parts =
      List.map2_exn(
        es,
        vs,
        ~f=(e, v) => {
          let t = TupleEntry.value(e);
          Option.value(of_entry(v), ~default=(t, t));
        },
      );
    Some(
      both(parts, ts => Typ.temp(Prod(TupleEntry.with_values(es, ts)))),
    );
  } else {
    None;
  };

/* A disagreement at an item, found by name and namespace. */
let at_members = (items, ~below) => {
  let at_member = (item: Sig.t) => {
    let compare = (~is_value, name, declared, find) => {
      let (a, b) =
        below(~is_value, declared, members => find(members, name));
      (Sig.map_typ(_ => a, item), Sig.map_typ(_ => b, item));
    };
    switch (Sig.member_of_item(item)) {
    | Some(Val(x, t)) => compare(~is_value=true, x, t, Sig.find_value)
    | Some(TypeManifest(x, t)) =>
      compare(~is_value=false, x, t, Sig.find_type_def)
    | Some(TypeAbstract(_))
    | None => (item, item)
    };
  };
  both(List.map(items, ~f=at_member), items =>
    Typ.temp(Sig(Closed(ClosedSig.of_items(items))))
  );
};

/* A disputed type is unknown, but a constructor that belongs to it
   still has a declaration. Keep its payload type for checking a use
   or a pattern. A constructor defined locally keeps its meaning. */
let disputed_type = (ctx, ~declared, actual) => {
  let rec recover = (ctx, declared: Typ.t, actual: Typ.t) => {
    Util.OptUtil.Syntax.(
      switch (declared.term, actual.term) {
      | (TypAbs(p, t), TypAbs(q, u)) =>
        let* (p, t, u) = Typ.shared_binders(ctx, p, t, q, u);
        /* As in narrowed, never unroll a recursive type again inside. */
        let ctx = Typ.bind_apart(ctx, p);
        let+ body =
          recover(
            ctx,
            Typ.weak_head_normalize(ctx, t),
            Typ.weak_head_normalize(ctx, u),
          );
        Typ.temp(TypAbs(p, body));
      | _ =>
        let variants = t =>
          Typ.get_sum_constructors(ctx, t) |> Option.value(~default=[]);
        let local = variants(actual);
        let (_, others, _) =
          ConstructorMap.venn_regions(
            ConstructorMap.same_constructor(Typ.fast_equal),
            variants(declared),
            local,
          );
        switch (local @ others) {
        | [] => None
        | variants =>
          Some(Typ.unknown_with_constructors(Typ.temp(Sum(variants))))
        };
      }
    );
  };
  Option.value(
    recover(
      ctx,
      MatchedTyp.head(ctx, declared),
      MatchedTyp.head(ctx, actual),
    ),
    ~default=Typ.temp(Unknown(Internal)),
  );
};

/* A nonliteral, such as an application or a name, can fail at the
   whole signature. Recover each member just as for a literal. Read
   both signatures on their own, while their siblings are in scope.
   As in narrowed, do not unfold a recursive type again inside. */
let supplied = (~at_binding=false, ctx, ~ana, actual) => {
  let rec compare = (visits, expected, ty) =>
    TypWalk.visit_pair(visits, expected, ty, () =>
      parts(
        visits,
        Typ.weak_head_normalize(ctx, expected),
        Typ.weak_head_normalize(ctx, ty),
      )
    )
  and parts = (visits, expected, ty) =>
    switch (Typ.term_of(expected), Typ.term_of(ty)) {
    | (Sig(declared), Sig(provided)) =>
      let want = Sig.items(declared);
      let own = Typ.resolved_items(~ctx, provided);
      let have = Sig.members(own);
      let required = Typ.sig_members(~ctx, declared);
      let local = lazy(Typ.supplied_members(~ctx, ~by=have, declared));
      /* The binding can have a wider signature inside the literal.
         A mismatch on one of its other members does not hide those. */
      let items =
        at_binding ? want @ missing_items(~ana_items=own, want) : want;
      let unknown = Typ.temp(Unknown(Internal));
      Some(
        at_members(
          items,
          ~below=(~is_value, written, find) => {
            let expected = Option.value(find(required), ~default=written);
            switch (find(have)) {
            | None => (expected, unknown)
            | Some(ty) when Typ.is_consistent(ctx, expected, ty) => (
                expected,
                expected,
              )
            /* A value at the implementation's T still refers to T.
               Resolving x : T to its public sum here would lose the
               constructors retained at the disputed member. */
            | Some(ty)
                when
                  Option.is_some(Typ.dependency(written))
                  && Option.exists(find(Lazy.force(local)), ~f=t =>
                       Typ.is_consistent(ctx, t, ty)
                     ) => (
                written,
                written,
              )
            | Some(ty) when !is_value => (
                ty,
                disputed_type(ctx, ~declared=expected, ty),
              )
            | Some(ty) =>
              Option.value(
                compare(visits, expected, ty),
                ~default=(ty, unknown),
              )
            };
          },
        ),
      );
    /* Recover at the places of the binding pattern, even if the
       supplied tuple failed to meet its type in that order. */
    | (Prod(es), Prod(ts)) when List.length(es) == List.length(ts) =>
      let ts =
        TupleEntry.arrange(
          ~place=Typ.label_claim,
          ~entry=Typ.label_claim,
          es,
          ts,
        );
      let ds =
        List.map2_exn(es, ts, ~f=(e, t) =>
          compare(visits, TupleEntry.value(e), TupleEntry.value(t))
        );
      tuple_disputes(es, ds, ~of_entry=Fn.id);
    | (List(e), List(t)) =>
      map_dispute(compare(visits, e, t), ~f=ty => Typ.temp(List(ty)))
    | _ => None
    };
  parts(
    TypWalk.visits(),
    MatchedTyp.head(ctx, ana),
    MatchedTyp.head(ctx, actual),
  );
};

/* A disagreement in either branch counts. Combine them at the members
   where they arose: a correct declaration in one branch doesn't settle
   a disagreement in another. If even the local definitions disagree
   there is no common alternative to the declared type. */
let join_disputes = (ctx, ds, ty) => {
  let rec join = (~is_value=true, ty, pairs) =>
    switch (List.filter(pairs, ~f=((a, b)) => !Typ.fast_equal(a, b))) {
    | [] => (ty, ty)
    | [d] => d
    | pairs =>
      let below = (~is_value=true, declared, project) =>
        join(
          ~is_value,
          declared,
          List.filter_map(pairs, ~f=((a, b)) =>
            Option.both(project(a), project(b))
          ),
        );
      if (!is_value || List.exists(pairs, ~f=((_, b)) => Typ.is_unknown(b))) {
        let actual =
          Typ.meet_all(
            ~empty=Typ.temp(Unknown(Internal)),
            ctx,
            List.map(pairs, ~f=fst),
          )
          |> Option.value(~default=ty);
        (
          actual,
          is_value
            ? Typ.temp(Unknown(Internal))
            : disputed_type(ctx, ~declared=ty, actual),
        );
      } else {
        switch (MatchedTyp.head(ctx, ty).term) {
        | Sig(s) =>
          at_members(Sig.items(s), ~below=(~is_value, declared, find) =>
            below(~is_value, declared, t =>
              switch (Typ.term_of(t)) {
              | Sig(s) => find(Sig.members(Sig.items(s)))
              | _ => None
              }
            )
          )
        | Prod(ts) =>
          let parts =
            List.mapi(ts, ~f=(i, entry) =>
              below(TupleEntry.value(entry), t =>
                switch (Typ.term_of(t)) {
                | Prod(es) =>
                  Option.map(List.nth(es, i), ~f=TupleEntry.value)
                | _ => None
                }
              )
            );
          both(parts, vs => Typ.temp(Prod(TupleEntry.with_values(ts, vs))));
        | List(t) =>
          let (a, b) =
            below(t, t =>
              switch (Typ.term_of(t)) {
              | List(elem) => Some(elem)
              | _ => None
              }
            );
          (Typ.temp(List(a)), Typ.temp(List(b)));
        | _ => (ty, ty)
        };
      };
    };
  switch (List.filter_map(ds, ~f=x => x)) {
  | [] => None
  | [d] => Some(d)
  | pairs => Some(join(ty, pairs))
  };
};
