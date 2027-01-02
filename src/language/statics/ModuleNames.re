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

let matched = (info, entries) => {
  let labels = Option.bind(info, ~f=(it: Info.pat) => it.label_inference);
  as_matched(labels, entries);
};

/* The fresh argument of a function uses the same correspondence as a
   pattern binding. In particular the source may give b before a. */
let rec parameter = (ctx, m, pat) => {
  let pat = Pat.unannotated(pat);
  switch (pat.term) {
  | Var(name) =>
    Option.value_map(
      Ctx.lookup_var(ctx, name),
      ~default=Known.nothing,
      ~f=Path.of_var,
    )
  | Tuple(entries) =>
    let info = StaticsBase.Map.lookup_pat(Pat.rep_id(pat), m);
    matched(info, entries)
    |> Option.value_map(~default=Known.nothing, ~f=ps =>
         Known.entries(List.map(ps, ~f=parameter(ctx, m)))
       );
  | Parens(_)
  | Projector(_)
  | Asc(_)
  | ListLit(_)
  | Cons(_)
  | Qualified(_)
  | Wild
  | Atom(_)
  | Constructor(_)
  | TypeParams(_)
  | Ap(_)
  | LabelLit(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => Known.nothing
  };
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
    let entry =
      switch (info) {
      | Some({ ctx, ty, _ }) => Path.entry(ctx, ty, known)
      | None => Known.entry(known)
      };
    matched(info, entries)
    |> Option.value(~default=[])
    |> List.concat_mapi(~f=(i, p) => known_of_vars(m, p, entry(i)));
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
    ) => {
  let names = known_of_vars(m_pat, pat, known);
  let bind = Path.bind(~ctx, ~scope);
  switch (declared) {
  | [] => (bind(names), empty)
  | _ =>
    let (private_, public) =
      List.partition_tf(names, ~f=((x, _)) =>
        List.mem(declared, TyVar.written(x), ~equal=String.equal)
      );
    (bind(public), bind(private_));
  };
};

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
      Sig.lookup(Typ.sig_members(~ctx, signature));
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
