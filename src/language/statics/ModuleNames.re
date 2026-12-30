/* A second name can denote a stable value, the exported paths of a
   module, or parts of a tuple in the order of its type's fields. */
type named =
  | Nothing
  | Value(Typ.t, Ctx.t)
  | Members(list((string, Typ.t, Ctx.module_aliases, Ctx.t)))
  | Parts(list(named));

/* The entries of a tuple in the order statics matched them with the fields of
   the type expected, as it noted. */
let as_matched =
    (
      ~rep_id: 'e => Id.t,
      label_inference: option(Info.label_inference(_)),
      entries: list(TupleEntry.t('e)),
    )
    : option(list('e)) =>
  switch (label_inference) {
  | Some(MultiLabelInference({ matched, _ })) =>
    let values = List.map(entries, ~f=TupleEntry.value);
    List.map(matched, ~f=id =>
      List.find(values, ~f=e => Id.equal(rep_id(e), id))
    )
    |> Option.all;
  /* The infos of a value that was put into a tuple are its own. */
  | Some(SingletonLabelInference(_))
  | None => None
  };

/* [m] has what the parts of [e] were found to be. */
let rec result_of = (e: Exp.t) =>
  switch (e.term) {
  | Parens(inner) =>
    let result = result_of(inner);
    phys_equal(result, inner) ? e : result;
  | Projector(_, e)
  | Let(_, _, e)
  | TyAlias(_, _, e)
  | ModuleExp(_, _, e)
  | Theorem(_, _, e)
  | Use(_, e)
  | Filter(_, e)
  | Seq(_, e) => result_of(e)
  | _ => e
  };

let rec named_by = (m: StaticsBase.Map.t, e: Exp.t): named => {
  named_at(m, e, StaticsBase.Map.lookup_exp(Exp.rep_id(e), m));
}
and named_at = (m, e: Exp.t, analyzed: option(Info.exp)): named =>
  switch (e.term, analyzed) {
  /* A lifted value names the same part as an explicit one-field tuple.
     The info before the lift can itself describe a tuple or another lift. */
  | (
      _,
      Some({
        label_inference:
          Some(SingletonLabelInference({ pre_labeled_info, _ })),
        _,
      }),
    ) =>
    Parts([named_at(m, e, Some(pre_labeled_info))])
  | (
      Var(_) | Constructor(_) | Dot(_) | Atom(_) | Asc(_) | Ap(_) | TypAp(_),
      Some({ cls, ctx, marks: [], _ }),
    ) =>
    ModuleHelpers.path_of(~cls, ctx, m, e)
    |> Option.value_map(~default=Nothing, ~f=path => Value(path, ctx))
  | (
      Parens(e) | Projector(_, e) | Let(_, _, e) | TyAlias(_, _, e) |
      ModuleExp(_, _, e) |
      Theorem(_, _, e) |
      Use(_, e) |
      Filter(_, e) |
      Seq(_, e),
      _,
    ) =>
    named_by(m, e)
  | (Module(items), _) =>
    Members(
      List.concat_map(items, ~f=item =>
        switch (StaticsBase.Map.lookup(Mod.rep_id(item), m)) {
        | Some(InfoMod({ exported_modules, ctx, _ })) =>
          List.map(exported_modules, ~f=((label, path, aliases)) =>
            (label, path, aliases, ctx)
          )
        | _ => []
        }
      ),
    )
  | (Tuple(entries), Some({ label_inference, elab_syn_ty, _ })) =>
    switch (
      as_matched(~rep_id=Exp.rep_id, label_inference, entries),
      Typ.term_of(elab_syn_ty),
    ) {
    | (Some(es), Prod(fields)) when List.length(es) == List.length(fields) =>
      Parts(List.map(es, ~f=named_by(m)))
    /* One with a label twice has fewer fields than entries. */
    | (Some(_) | None, _) => Nothing
    }
  | (
      Var(_) | Constructor(_) | Dot(_) | Tuple(_) | Asc(_) | Ap(_) |
      DeferredAp(_) |
      TypAp(_) |
      If(_) |
      Match(_) |
      ListLit(_) |
      Cons(_) |
      ListConcat(_) |
      TupleExtension(_) |
      Fun(_) |
      TypFun(_) |
      FixF(_) |
      Forall(_) |
      Test(_) |
      HintedTest(_) |
      UnOp(_) |
      BinOp(_) |
      BuiltinFun(_) |
      Closure(_) |
      Atom(_) |
      DrvQuote(_) |
      LivelitName(_) |
      LabelLit(_) |
      Deferral(_) |
      Undefined |
      Invalid(_) |
      EmptyHole |
      MultiHole(_) |
      DynamicErrorHole(_),
      _,
    ) =>
    Nothing
  };

/* Only an identity carried at the same member in every result can
   close an escaping path. Reuse the checked aliases for a named
   result, including a result bound in an intervening block. */
let carried = (~same, ~up, m, e) => {
  let root = name =>
    Typ.temp(
      TypeMember({
        up,
        root: ValueRoot(name),
      }),
    );
  let through = (~find, aliases) =>
    List.filter_map(aliases, ~f=((from, target)) =>
      Option.map(Typ.rebase(~find, from), ~f=path => (target, path))
    );
  let rec paths = e => {
    let e = result_of(e);
    switch (e.term) {
    | Parens(e) => paths(e)
    | If(_, a, b) => common([a, b])
    | Match(_, branches) => common(List.map(branches, ~f=snd))
    | _ =>
      switch (named_by(m, e)) {
      | Members(members) =>
        List.concat_map(
          members,
          ~f=((label, owner, aliases, _)) => {
            let here = root(label);
            let find = p => Option.some_if(same(p, owner), here);
            [(owner, here), ...through(~find, aliases)];
          },
        )
      | Value(path, ctx) =>
        let owner = Typ.canonical_path(ctx, path);
        let find = (p: Typ.t) =>
          switch (p.term) {
          | Path(Select(base, ModuleStep, { term: Label(label), _ }))
              when same(base, owner) =>
            Some(root(label))
          | _ => None
          };
        through(~find, Typ.member_aliases(ctx, owner));
      | Parts(_)
      | Nothing => []
      }
    };
  }
  and common = es =>
    switch (es) {
    | [] => []
    | [e, ...rest] =>
      List.fold(
        rest,
        ~init=paths(e),
        ~f=(acc, e) => {
          let other = paths(e);
          List.filter(acc, ~f=pair =>
            List.mem(other, pair, ~equal=((p, q), (r, s)) =>
              same(p, r) && same(q, s)
            )
          );
        },
      )
    };
  paths(e);
};

/* Close the result once with all the identities known at its exit.
   A direct sibling keeps its label. A hidden path without an owner
   here may still have one among the returned module's second names. */
let leaving = (~inner, ~outer, ~siblings=Ctx.TyVarMap.empty, ~body=?, m, ty) => {
  let remaining = ref(None);
  let aliases = lazy(Hashtbl.create((module Int)));
  let same = Typ.same_path(~same_type=Typ.equal_up_to_aliases(inner));
  /* Test each route through the signature the client actually
     receives. A coercion can preserve identity and still remove
     the very member we need. Another alias may keep it. */
  let rec destination = (via: Typ.t) => {
    open Util.OptUtil.Syntax;
    let* (receiver, label) =
      switch (via.term) {
      | TypeMember({ root: ValueRoot(label), _ }) => Some((ty, label))
      | Path(Select(owner, ModuleStep, { term: Label(label), _ })) =>
        let* (signature, parent) = destination(owner);
        let+ receiver =
          Sig.find_value(Typ.sig_members(~ctx=inner, signature), parent);
        (receiver, label);
      | _ => None
      };
    let+ signature = Typ.head_sig(inner, receiver);
    (signature, label);
  };
  let on_hidden = (~depth, ~scope, ~reopen, path, root) => {
    let up = depth - 1;
    let available =
      up < 0
        ? []
        : Hashtbl.find_or_add(Lazy.force(aliases), up, ~default=() =>
            Option.value_map(body, ~default=[], ~f=carried(~same, ~up, m))
          );
    /* Match the identity of a prefix, retaining the view used by
       the original expression. In particular, in f((m:Small)) a
       name for m can supply the wide argument before the cast,
       or a name for (m:Small) can supply the argument directly. */
    /* The maker can be a relative g inside P and P.g on the way out.
       Use the declaration of g to recover the same checked identity.
       Temporary nodes share an id and cannot identify a declaration. */
    let original = p => {
      let site =
        switch (Typ.term_of(reopen(p))) {
        | Var(x) => TyVar.site(x)
        | _ => None
        };
      let at_site = via =>
        switch (site) {
        | Some(Binder(id)) when !Id.equal(id, Id.invalid) =>
          Option.exists(destination(via), ~f=((s, name)) =>
            Option.exists(
              Sig.value_name_id(Sig.items(s), name),
              ~f=Id.equal(id),
            )
          )
        | _ => false
        };
      List.find_map(available, ~f=((from, via)) =>
        Option.some_if(same(p, via) || at_site(via), from)
      );
    };
    let find = p => {
      let source =
        phys_equal(inner, scope)
          ? p
          : Typ.rebase(~find=original, p)
            |> Option.value(~default=p)
            |> reopen;
      let source = Typ.canonical_path(scope, source);
      let same_view = via =>
        destination(via)
        |> Option.bind(~f=((s, label)) =>
             Sig.find_value(Typ.sig_members(~ctx=inner, s), label)
           )
        |> Option.exists(~f=dest =>
             switch (
               Typ.path_sig(scope, reopen(p)),
               Typ.head_sig(inner, dest),
             ) {
             | (Some(a), Some(b)) =>
               Typ.equal_up_to_aliases(
                 inner,
                 Typ.temp(Sig(Closed(a))),
                 Typ.temp(Sig(b)),
               )
             | (None, None) => true
             | _ => false
             }
           );
      List.find_map(available, ~f=((old, via)) =>
        Option.some_if(same(source, old) && same_view(via), via)
      );
    };
    /* A call has more than one root. Naming its function alone
       does not make its argument available, nor the reverse. */
    let alias = Typ.rebase(~find, path);
    let lost =
      switch (alias) {
      | None => Some(root)
      | Some(p) =>
        TypWalk.find_root(p, ~f=x =>
          !Ctx.TyVarMap.mem(siblings, x)
          && Option.is_none(Ctx.lookup_var_named(outer, x))
        )
      };
    switch (lost) {
    | Some(x) =>
      /* Keep the original owner for the diagnostic. A partially
         rewritten path has no declaration in either scope. */
      remaining := Some((path, x));
      Some(reopen(path));
    | None => alias
    };
  };
  let ty =
    Typ.leave_scope(
      ~keep=Ctx.TyVarMap.mem(siblings),
      ~on_hidden,
      ~inner,
      ~outer,
      ty,
    );
  let closed =
    Ctx.TyVarMap.is_empty(siblings) ? ty : Typ.bind_paths(~siblings, ty);
  (closed, remaining^);
};

/* A written view applies at the fields statics matched, including
   a lifted singleton. A field that hides a type gets a new owner
   whether the annotation is on that field or on the whole pattern. */
let rec ascribed = (ctx, ty, named) =>
  switch (named) {
  | Parts(parts) =>
    switch (Typ.term_of(MatchedTyp.head(ctx, ty))) {
    | Prod(fields) when List.length(fields) == List.length(parts) =>
      Parts(
        List.map2_exn(fields, parts, ~f=(field, part) =>
          ascribed(ctx, TupleEntry.value(field), part)
        ),
      )
    | _ => named
    }
  | Value(_)
  | Members(_) when Typ.hides_members(ctx, ty) => Nothing
  | Value(path, inside) => Value(Typ.value_view(ctx, path, ty), inside)
  | Members(_)
  | Nothing => named
  };

/* The path each variable of [pat] is bound to, in the order they are bound. By
   its place, as a pattern can have two of one name. [m] has what the parts of
   [pat] were found to be. */
let rec paths_of_vars =
        (m: StaticsBase.Map.t, pat: Pat.t, named: named)
        : list((TyVar.t, named)) =>
  switch (pat.term, named) {
  | (Var(x), (Value(_) | Members(_)) as named) => [
      (TyVar.at(x, Binder(Pat.rep_id(pat))), named),
    ]
  | (Parens(pat) | Projector(_, pat), _) => paths_of_vars(m, pat, named)
  | (Tuple(entries), Parts(parts)) =>
    let label_inference =
      switch (StaticsBase.Map.lookup(Pat.rep_id(pat), m)) {
      | Some(InfoPat({ label_inference, _ })) => label_inference
      | Some(
          InfoExp(_) | InfoTyp(_) | InfoTPat(_) | InfoDrv(_) | InfoMod(_) |
          InfoSig(_) |
          InfoHyp(_) |
          InfoMPat(_) |
          InfoLabel(_) |
          Secondary(_),
        )
      | None => None
      };
    /* As many as there are fields are in the order of these. */
    switch (as_matched(~rep_id=Pat.rep_id, label_inference, entries)) {
    | Some(pats) when List.length(pats) == List.length(parts) =>
      List.map2_exn(pats, parts, ~f=paths_of_vars(m)) |> List.concat
    | Some(_)
    | None => []
    };
  | (Asc(p, _), _) =>
    switch (StaticsBase.Map.lookup_pat(Pat.rep_id(pat), m)) {
    | Some({ syn_ty: ty, ctx, marks: [], _ }) =>
      paths_of_vars(m, p, ascribed(ctx, ty, named))
    | _ => []
    }
  | (Var(_) | Tuple(_), _)
  | (
      Qualified(_) | Wild | Atom(_) | Constructor(_) | TypeParams(_) | Ap(_) |
      Cons(_) |
      ListLit(_) |
      LabelLit(_) |
      Invalid(_) |
      EmptyHole |
      MultiHole(_),
      _,
    ) =>
    []
  };

/* Sort owners before the expressions that use them. Aliases can
   share both operands of a call. The depth depends on the path alone. */
let depth = {
  let paths = ObjectTable.create();
  let rec depth = (path: Typ.t) =>
    switch (Typ.term_of(path)) {
    | Var(_) => 0
    | _ =>
      ObjectTable.find_or_add(paths, path, () =>
        List.fold(TypWalk.parts(path), ~init=0, ~f=(d, part) =>
          Int.max(d, 1 + depth(part))
        )
      )
    };
  depth;
};

/* Binding an item already found the paths of all the parts of its
   pattern. Keep those of exported modules while their context is here,
   including a fresh name for a module with no other name. */
let exported = (ctx, entries) =>
  List.filter_map(entries, ~f=((label, entry: Ctx.var_entry)) =>
    if (Option.is_some(entry.stands_for) || Typ.is_module(ctx, entry.typ)) {
      switch (entry.stands_for) {
      | Some(path) => Some((label, path, Typ.member_aliases(ctx, path)))
      | None =>
        Some((label, Typ.temp(Var(entry.name)), entry.member_aliases))
      };
    } else {
      None;
    }
  );

type export = {
  name: TyVar.t,
  destination: Typ.t,
  path: Typ.t,
  aliases: Ctx.module_aliases,
  inside: Ctx.t,
};

type bindings = Ctx.TyVarMap.t((option(Typ.t), Ctx.module_aliases));

let empty = Ctx.TyVarMap.empty;
let at_binder = (notes, name, ctx) =>
  switch (Ctx.TyVarMap.find(notes, name)) {
  | None => ctx
  | Some(data) =>
    Ctx.note_modules(Ctx.TyVarMap.set(empty, ~key=name, ~data), ctx)
  };

let note =
    (
      ~ctx: Ctx.t,
      ~scope: Ctx.t,
      ~declared: list(Var.t)=[],
      (pat: Pat.t, m_pat: StaticsBase.Map.t),
      (def: Exp.t, m_def: StaticsBase.Map.t),
    )
    : bindings => {
  let is_declared = ((x, _)) =>
    List.mem(declared, TyVar.written(x), ~equal=String.equal);
  let is_bound = (ctx, path) =>
    List.for_all(Typ.free_vars(path), ~f=Typ.is_bound(ctx));
  let with_spelling = (path, name) => {
    let spelling: IdTagged.IdTag.called = {
      name,
      args: [],
    };
    IdTagged.with_called([spelling], path);
  };
  let paths =
    paths_of_vars(m_pat, pat, named_by(m_def, def))
    |> List.filter(~f=Fn.non(is_declared))
    |> List.concat_map(~f=((x, named)) =>
         switch (Ctx.lookup_var_named(scope, x)) {
         | Some({ name, _ }) =>
           let root = Typ.temp(Var(name));
           switch (named) {
           | Value(written, inside) =>
             let path = Typ.canonical_path(inside, written);
             /* The identity is independent of spelling. Keep the latter
                for a client outside this temporary binding. */
             let path =
               switch (written.term) {
               | Path(Call(_) | Instantiate(_) | Narrow(_))
                   when !phys_equal(written, path) =>
                 with_spelling(path, written)
               | _ => path
               };
             [
               {
                 name,
                 destination: root,
                 path,
                 aliases: Typ.member_aliases(inside, path),
                 inside,
               },
             ];
           | Members(members) =>
             List.map(members, ~f=((label, path, aliases, inside)) =>
               {
                 name,
                 destination: Typ.project(~last=ModuleStep, root, [label]),
                 path,
                 aliases,
                 inside,
               }
             )
           | Nothing
           | Parts(_) => []
           };
         | None => []
         }
       );
  /* A type argument leaves the same bindings as a value argument.
     Expose the paths it depends on before sorting the owners. */
  let in_types = (f, ty) =>
    !Typ.has_projection(ty)
      ? ty
      : Typ.map_term(
          ~f_typ=
            TypWalk.once((go, t) =>
              switch (Typ.term_of(t)) {
              | Path(Select(_, TypeStep, _)) => go(f(t))
              | _ => go(t)
              }
            ),
          ty,
        );
  let prepare = export => {
    let close = ty => {
      let ty = Typ.leave_scope(~inner=export.inside, ~outer=ctx, ty);
      in_types(Typ.canonical_path(export.inside), ty);
    };
    let path =
      is_bound(ctx, export.path)
        ? export.path : TypWalk.map_path_types(close, export.path);
    /* A name that is needed to write the call again can go out of
       scope even if the path for identity needs no change, as in
       [type D = Desk in f((Big : D))]. */
    let path =
      switch (IdTagged.called(path)) {
      | [{ name, args: [] }] when !is_bound(ctx, name) =>
        let name =
          Typ.spelled_path(export.inside, name)
          |> TypWalk.map_path_types(close);
        with_spelling(path, name);
      | _ => path
      };
    phys_equal(path, export.path)
      ? export
      : {
        ...export,
        path,
      };
  };
  let compare = (a, b) => Int.compare(depth(a.path), depth(b.path));
  let ordered = exports =>
    List.stable_sort(List.map(exports, ~f=prepare), ~compare);
  /* Bind a module before its members, in whichever order they were
     exported. Only the first new owner of a departing module has to
     carry its aliases. The other names already go through that one. */
  let rec bind = (own, notes, paths) =>
    switch (paths) {
    | [] => notes
    | [{ name, destination, path, aliases, inside }, ...rest] =>
      let find = path =>
        List.Assoc.find(
          own,
          path,
          ~equal=Typ.same_path(~same_type=Typ.equal_up_to_aliases(inside)),
        );
      let survives =
        if (is_bound(ctx, path)) {
          Some(path);
        } else {
          let in_type =
            in_types(t => Option.value(Typ.rebase(~find, t), ~default=t));
          Option.filter(
            Typ.rebase(~find, ~in_type, path),
            ~f=is_bound(scope),
          );
        };
      switch (survives) {
      | Some(to_) =>
        let notes =
          Ctx.TyVarMap.update(notes, name, ~f=old =>
            switch (Typ.term_of(destination)) {
            | Var(_) => (Some(to_), [])
            | _ =>
              let (_, members) = Option.value(old, ~default=(None, []));
              (None, [(destination, to_), ...members]);
            }
          );
        bind(own, notes, rest);
      | None =>
        let find = from =>
          Option.some_if(Typ.equal(from, path), destination);
        let nested =
          List.filter_map(aliases, ~f=((from, to_)) =>
            Option.map(Typ.rebase(~find, from), ~f=destination =>
              {
                name,
                destination,
                path: to_,
                aliases: Typ.member_aliases(inside, to_),
                inside,
              }
            )
          );
        let pending =
          switch (nested) {
          | [] => rest
          | _ => List.merge(ordered(nested), rest, ~compare)
          };
        bind([(path, destination), ...own], notes, pending);
      };
    };
  bind([], Ctx.TyVarMap.empty, ordered(paths));
};

/* A checked binding can export a value together with the owner
   of its type. The value may step to a bare 1 before the binding
   runs. Keep only the equations needing a sibling in the result.
   As long as the expression still establishes that equation, use
   the type it supplies in scope, e.g. A.T where M is another A. */
let checked_exports = (~ctx, ~body, m, closed, items) => {
  let signature =
    switch (Typ.term_of(closed)) {
    | Sig(s) => s
    | _ => assert(false)
    };
  let own = Sig.items(signature);
  /* Only a second name can introduce a new sibling when closing
     the view. Without one, look just for dependencies already there.
     In particular, T=M.T need not expand every earlier M.T. */
  let paths =
    Typ.has_projection(closed)
    && (
      switch (named_by(m, body)) {
      | Members([]) =>
        List.exists(items, ~f=item => !List.is_empty(Mod.exported(item)))
        || List.exists(
             Typ.sig_members(~ctx, signature),
             ~f=
               fun
               | Sig.Val(_, ty)
               | TypeManifest(_, ty) => Typ.needs_owner(ty)
               | TypeAbstract(_) => false,
           )
      | _ => true
      }
    );
  let lookup =
    if (paths) {
      let (view, _) =
        leaving(~inner=ctx, ~outer=Ctx.empty, ~body, m, closed);
      switch (Typ.term_of(view)) {
      | Sig(s) => Sig.lookup(Typ.sig_members(~ctx, s))
      | _ => assert(false)
      };
    } else {
      _ => Sig.Missing;
    };
  let lost = item =>
    List.filter_map(
      Mod.exported(item),
      ~f=((x, ty)) => {
        /* The maker can still be in scope when the elaboration
           is checked by itself. Read back its hidden selections. */
        let ty = Typ.resolve_vars(ctx, ty);
        let entry =
          Option.is_some(Mod.type_name(item))
            ? Sig.TypeManifest(x, ty) : Sig.Val(x, ty);
        /* An elaborated module binding can now be a let. This
           spelling change leaves an established equation intact. */
        let present = Sig.definition(lookup(Sig.key(entry)));
        Option.some_if(
          !Option.exists(present, ~f=Typ.equal_up_to_aliases(ctx, ty)),
          entry,
        );
      },
    );
  let equations = List.concat_map(items, ~f=lost);
  let members =
    if (List.is_empty(equations)) {
      own;
    } else {
      List.map(
        own,
        ~f=item => {
          let restored = {
            open Util.OptUtil.Syntax;
            let* entry = Sig.member_of_item(item);
            let+ ty = Sig.definition(Sig.lookup(equations, Sig.key(entry)));
            Sig.map_typ(_ => ty, item);
          };
          Option.value(restored, ~default=item);
        },
      );
    };
  let items =
    if (!paths) {
      items;
    } else {
      let read = (x, key) =>
        switch (lookup(key)) {
        | Manifest(ty) when Option.is_some(Typ.dependency(ty)) =>
          Some((x, Typ.erase_hidden(ctx, ty)))
        | _ => None
        };
      ModuleHelpers.exported_names(items)
      |> List.map(~f=((item, exported: ModuleHelpers.exported)) => {
           let entries =
             switch (exported.type_) {
             | Some(x) => Option.to_list(read(x, TypeRoot(x)))
             | None =>
               List.filter_map(exported.values, ~f=((_, x)) =>
                 read(x, ValueRoot(x))
               )
             };
           Mod.with_exports(entries, item);
         });
    };
  (items, members);
};
