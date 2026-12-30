/* What an expression gives in the end. */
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

/* Close the result once with all the identities known at its exit.
   A direct sibling keeps its label. A hidden path without an owner
   here may still have one among the returned module's second names. */
let leaving =
    (~inner, ~outer, ~siblings=Ctx.TyVarMap.empty, ~known=Known.nothing, ty) => {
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
            Path.places_in(inner, ~up, known)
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

/* The entries of a tuple pattern in the order statics matched them with the
   fields of the type, as it noted. */
let as_matched =
    (
      label_inference: option(Info.label_inference(_)),
      entries: list(TupleEntry.t(Pat.t)),
    )
    : option(list(Pat.t)) =>
  switch (label_inference) {
  | Some(MultiLabelInference({ matched, _ })) =>
    let values = List.map(entries, ~f=TupleEntry.value);
    List.map(matched, ~f=id =>
      List.find(values, ~f=p => Id.equal(Pat.rep_id(p), id))
    )
    |> Option.all;
  /* The infos of a value that was put into a tuple are its own. */
  | Some(SingletonLabelInference(_))
  | None => None
  };

/* What is known of each variable of [pat] where it matches a value of which
   [known] is, in the order they are bound. By its place, as a pattern can have
   two of one name. [m] has what the parts of [pat] were found to be. */
let rec known_of_vars =
        (m: StaticsBase.Map.t, pat: Pat.t, known: Known.t)
        : list((TyVar.t, Known.t)) => {
  let info = StaticsBase.Map.lookup_pat(Pat.rep_id(pat), m);
  switch (pat.term) {
  | _ when Known.is_nothing(known) => []
  | Var(x) => [(TyVar.at(x, Binder(Pat.rep_id(pat))), known)]
  | Parens(pat)
  | Projector(_, pat) => known_of_vars(m, pat, known)
  | Asc(p, _) =>
    switch (info) {
    | Some({ syn_ty, ctx, marks: [], _ }) =>
      known_of_vars(m, p, Path.ascribed(ctx, syn_ty, known))
    | Some(_)
    | None => []
    }
  | Tuple(entries) =>
    let label_inference =
      Option.bind(info, ~f=({ label_inference, _ }: Info.pat) =>
        label_inference
      );
    as_matched(label_inference, entries)
    |> Option.value(~default=[])
    |> List.concat_mapi(~f=(i, p) =>
         known_of_vars(m, p, Known.entry(known, i))
       );
  | ListLit(ps) =>
    List.concat_map(ps, ~f=p => known_of_vars(m, p, Known.element_of(known)))
  | Cons(p, rest) =>
    known_of_vars(m, p, Known.element_of(known))
    @ known_of_vars(m, rest, Known.elements(Known.element_of(known)))
  | Qualified(_)
  | Wild
  | Atom(_)
  | Constructor(_)
  | TypeParams(_)
  | Ap(_)
  | LabelLit(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => []
  };
};

let empty = Ctx.TyVarMap.empty;
let at_binder = (notes, name, ctx) =>
  switch (Ctx.TyVarMap.find(notes, name)) {
  | None => ctx
  | Some(data) =>
    Ctx.note_known(Ctx.TyVarMap.set(empty, ~key=name, ~data), ctx)
  };

let note =
    (
      ~ctx: Ctx.t,
      ~scope: Ctx.t,
      ~declared: list(Var.t)=[],
      (pat: Pat.t, m_pat: StaticsBase.Map.t),
      known: Known.t,
    )
    : Ctx.TyVarMap.t(Known.t) =>
  known_of_vars(m_pat, pat, known)
  |> List.filter(~f=((x, _)) =>
       !List.mem(declared, TyVar.written(x), ~equal=String.equal)
     )
  |> Path.bind(~ctx, ~scope);

/* A checked binding can export a value together with the owner
   of its type. The value may step to a bare 1 before the binding
   runs. Keep only the equations needing a sibling in the result.
   As long as the expression still establishes that equation, use
   the type it supplies in scope, e.g. A.T where M is another A. */
let checked_exports = (~ctx, ~known: Known.t, closed, items) => {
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
      switch (known) {
      | { at: None, parts: Nothing } =>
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
      let (view, _) = leaving(~inner=ctx, ~outer=Ctx.empty, ~known, closed);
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
