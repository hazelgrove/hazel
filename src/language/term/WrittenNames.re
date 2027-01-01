module T = TermBase.Typ;
module E = TermBase.Exp;

module Make = IdTagged.FreshGrammar;

/* Names to take outside a signature or module that would capture them. */
type saved = {
  signature: bool,
  mutable types: list((T.t, string)),
  mutable values: list((string, string)),
};
let empty = (~signature=false, ()) => {
  signature,
  types: [],
  values: [],
};

type binding = {
  name: TyVar.t,
  site: option(TyVar.t),
  sibling: option(int),
  member: option(saved),
  /* A type alias body or the sum which declared a constructor. */
  definition: option(T.t),
  change: ref(bool),
  mutable mentioned: bool,
  label: string,
  text: string,
};
type scope = {
  types: String.Map.t(list(binding)),
  values: String.Map.t(list(binding)),
  depth: int,
  in_definition: bool,
};

/* A type without names prints as it stands. It can be shared in more
   places than we can afford to visit. */
let names =
  TypWalk.somewhere((ty: T.t) =>
    TermBase.holds_other_terms(ty)
    || (
      switch (T.written_term(ty)) {
      | Var(_)
      | TypeMember(_)
      | Rec(_)
      | Poly(_)
      | TypAbs(_) => true
      | _ => false
      }
    )
  );

let refers =
  TypWalk.somewhere(~in_names=true, (ty: T.t) =>
    switch (T.written_term(ty)) {
    | TypeMember(_) => true
    | _ => false
    }
  );

/* The names that [of_term] finds in a type and in all types in it. */
let names_in = (of_term: T.term => list(string)): (T.t => String.Set.t) => {
  /* VALID for good: it depends on the type alone. */
  let table = ObjectTable.create();
  let rec go = (ty: T.t) =>
    names(ty)
      ? ObjectTable.find_or_add(table, ty, () =>
          String.Set.union_list([
            String.Set.of_list(of_term(T.written_term(ty))),
            ...List.map(TypWalk.parts(ty), ~f=go),
          ])
        )
      : String.Set.empty;
  go;
};
let quantified =
  names_in(
    fun
    | Poly(p, _) => List.map(TPat.tyvars_of(p), ~f=TyVar.written)
    | _ => [],
  );
let members =
  names_in(
    fun
    | TypeMember({ root: TypeRoot(x) | ValueRoot(x), _ }) => [x]
    | _ => [],
  );

/* Only a member reference names a sibling. A free variable with the
   same spelling is from outside. Use nonrec if the current or a later
   declaration would capture it. If the equation also needs a later
   member, keep the forward scope and name the outer binder apart. */
let for_display = items => {
  let name = item =>
    Sig.declares_type(item)
      ? Option.map(Sig.declared_by(item), ~f=fst) : None;
  let later =
    ref(
      String.Set.of_list(List.filter_map(ClosedSig.items(items), ~f=name)),
    );
  ClosedSig.map(
    (item: Sig.t): Sig.t => {
      let future = later^;
      Option.iter(name(item), ~f=x => later := Set.remove(future, x));
      switch (item.term) {
      | SigType(tp, Some(ty))
          when
            !TPat.in_previous_scope(tp, ty)
            && List.exists(TypWalk.type_dependencies(ty), ~f=x =>
                 Set.mem(future, TyVar.written(x))
               )
            && !Set.exists(members(ty), ~f=Set.mem(future)) => {
          ...item,
          term: SigType(TPat.temp(Nonrec(tp)), Some(ty)),
        }
      | SigType(_)
      | SigLet(_)
      | SigModule(_)
      | SigHole(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => item
      };
    },
    items,
  );
};

/* Whether [ty] is written alike in both scopes: all that it looks up is the
   same in them. A type can be in more places than we can afford to visit, and
   under other binders in each, so it is written once for all such scopes. */
let written_alike = (ty: T.t, a: scope, b: scope): bool => {
  let same = (of_scope, name) =>
    phys_equal(
      Map.find_multi(of_scope(a), name),
      Map.find_multi(of_scope(b), name),
    );
  let values = (scope: scope) => scope.values;
  let same_name = name =>
    same(scope => scope.types, name)
    && same(values, name)
    /* What captures a value is looked up by its label. */
    && List.for_all(Map.find_multi(a.values, name), ~f=b =>
         same(values, b.label)
       );
  phys_equal(a, b)
  /* An expression can look up any name, also one that no type has. */
  || !TermBase.holds_expressions(ty)
  && List.for_all(TypWalk.free_vars(ty), ~f=x =>
       same_name(TyVar.written(x))
     )
  /* A member of a signature around it is found by the depth. */
  && (
    TypWalk.member_depth(ty) <= 0
    || a.depth == b.depth
    && Set.for_all(members(ty), ~f=same_name)
  )
  /* Of a quantifier's names it is asked only whether they are taken. */
  && Set.for_all(quantified(ty), ~f=name =>
       Bool.equal(Map.mem(a.types, name), Map.mem(b.types, name))
     );
};

/* Opening a sibling path can replace its module with a signature,
   including a recursive one. From there on the receiver is a type,
   even in the middle of a path. A value M still reads as M.T. */
let projection = (t: T.t): T.t => {
  let rec from_type = (t: T.t) =>
    switch (T.written_term(t)) {
    | Rec(_)
    | Sig(Closed(_))
    | ProdProjection(_) => true
    | Parens(inner)
    | Projector(_, inner)
    | Path(Select(inner, _, _)) => from_type(inner)
    | _ => false
    };
  switch (T.written_term(t)) {
  | Path(Select(p, _, l))
      when
        IdTagged.IdTag.selected(Grammar.written(t).annotation)
        && from_type(p) =>
    T.with_term(t, ProdProjection(p, l))
  | _ => t
  };
};

let apart =
    (
      ~ctx=?,
      ~same_type=Equality.semantic.typ,
      ~keep=(~exposed as _, _) => (),
      any: TermBase.Any.t,
    ) => {
  let variables = ref([]);
  /* One node, even one binder id, can occur in more than one scope.
     Record the choices in traversal order, one for each occurrence. */
  let choices = Queue.create();
  let taken = lazy(ref(List.map(variables^, ~f=TyVar.written)));
  let fresh = x => {
    let taken = Lazy.force(taken);
    let y = Var.free_name(x, taken^);
    taken := [y, ...taken^];
    y;
  };
  let changed = ref(false);
  /* A constructor without a visible binder can still be read at
     its sum. Keep one meaning per spelling until two uses disagree. */
  let unbound = ref(String.Map.empty);
  let mark = b => {
    b.change := true;
    changed := true;
  };
  /* One scope walk. Discover clashes, then replay the same choices if
     any spellings changed. A later use can change an earlier binder. */
  let walk = (~write, ~number) => {
    /* Each type as it was written, with the scope that it was in. */
    let written = TypWalk.visits();
    let note = x =>
      if (!write) {
        variables := [x, ...variables^];
      };
    let bind = (~member=?, ~sibling=?, ~site=?, ~label=?, ~definition=?, name) => {
      /* A pending binder's private name is never a name in the
         print. Do not let it displace an alias between two steps. */
      if (Option.for_all(label, ~f=String.equal(TyVar.written(name)))) {
        note(name);
        Option.iter(site, ~f=note);
      };
      let change =
        if (write) {
          Queue.dequeue_exn(choices);
        } else {
          let choice = ref(false);
          Queue.enqueue(choices, choice);
          choice;
        };
      let written = TyVar.written(name);
      let original = Option.value(label, ~default=written);
      let text =
        ! change^
          ? original
          : Option.is_some(label)
              ? {
                let base = Stdlib.String.uncapitalize_ascii(original);
                Token.is_ctr(original)
                  ? fresh(
                      Token.is_var(base) && !Token.is_keyword(base)
                        ? base : "m" ++ original,
                    )
                  : fresh(Var.next_name(original));
              }
              : number(name);
      {
        name,
        label: original,
        member,
        site,
        sibling,
        definition,
        change,
        mentioned: false,
        text,
      };
    };
    let add = (scope, b) => {
      ...scope,
      types: Map.add_multi(scope.types, ~key=TyVar.written(b.name), ~data=b),
    };
    /* Only a binder between the use and what it means can capture it.
       Keep a member's name. At a clash with one, move the outer binder.
       If both are fixed, save the name outside the first one in the way. */
    let resolve = (above, target, original, save) => {
      let movable = b => Option.is_none(b.member);
      let (outer, rest) = List.split_while(List.rev(above), ~f=movable);
      switch (rest, target) {
      /* The chosen fresh name is distinct from every sibling. */
      | (_, Some(b)) when b.change^ => b.text
      | ([], _) =>
        if (!write) {
          List.iter(outer, ~f=mark);
        };
        Option.value_map(target, ~default=original, ~f=b => b.text);
      | (_, Some(b)) when movable(b) =>
        if (!write) {
          mark(b);
        };
        b.text;
      | ([b, ..._], _) =>
        if (write) {
          save(Option.value_exn(b.member), original);
        } else {
          List.iter(outer, ~f=mark);
          changed := true;
          original;
        }
      };
    };
    let save_value = (saved: saved, x) => {
      switch (List.Assoc.find(saved.values, x, ~equal=String.equal)) {
      | Some(y) => y
      | None =>
        let y = fresh(Token.is_ctr(x) ? "m" : Var.next_name(x));
        saved.values = [(x, y), ...saved.values];
        y;
      };
    };
    let save_type = (saved: saved, t, base) => {
      switch (List.Assoc.find(saved.types, t, ~equal=Equality.semantic.typ)) {
      | Some(y) => y
      | None =>
        let y = fresh(Var.next_name(base));
        saved.types = [(t, y), ...saved.types];
        y;
      };
    };
    let matches = (sibling, x, b) =>
      switch (sibling, b.sibling) {
      | (Some(d), Some(d2)) => d == d2
      /* A signature ascription can leave its sibling references
         in the value it describes. Beyond the closed signatures
         these name the members of the module itself. */
      | (Some(0), None) => Option.is_some(b.member)
      | (None, None) =>
        TyVar.equal(x, b.name) || Option.exists(b.site, ~f=TyVar.equal(x))
      | _ => false
      };
    /* A closed signature can still contain syntax that has not
       been resolved, such as a piece of an unfinished item. With no
       resolved binding, a written name sees the preceding declarations. */
    let lookup = (sibling, x, bs) =>
      switch (List.find(bs, ~f=matches(sibling, x))) {
      | None
          when
            Option.is_none(sibling) && Option.is_some(TyVar.as_written(x)) =>
        List.find(bs, ~f=b => Option.is_some(b.sibling))
      | other => other
      };
    let use = (~sibling=?, scope, x) => {
      note(x);
      let name = TyVar.written(x);
      let same = Map.find_multi(scope.types, name);
      let target = lookup(sibling, x, same);
      Option.iter(target, ~f=b => b.mentioned = true);
      let above =
        List.take_while(same, ~f=b =>
          !Option.exists(target, ~f=phys_equal(b))
        );
      resolve(above, target, name, (saved, x) =>
        save_type(saved, Make.Typ.var(x), x)
      );
    };
    /* A pending item binds its internal name but the reader will
       bind its label. A finished item only binds a path root. */
    let add_value = (scope: scope, b) => {
      let add = (vs, x) => Map.add_multi(vs, ~key=x, ~data=b);
      let x = TyVar.written(b.name);
      let values = add(scope.values, x);
      {
        ...scope,
        values: String.equal(x, b.label) ? values : add(values, b.label),
      };
    };
    let rec head = (ty: T.t) =>
      switch (T.written_term(ty)) {
      | TypAbs(_, t)
      | Rec(_, t)
      | Parens(t)
      | Projector(_, t) => head(t)
      | _ => ty
      };
    let constructors = (scope, member, ty) => {
      let sum = head(ty);
      switch (T.written_term(sum)) {
      | Sum(entries) =>
        List.fold(entries, ~init=scope, ~f=(scope, entry) =>
          switch (entry) {
          | Variant(x, _, _) =>
            add_value(
              scope,
              bind(~member, ~label=x, ~definition=sum, TyVar.at(x, Builtin)),
            )
          | BadEntry(_) => scope
          }
        )
      | _ => scope
      };
    };
    let visible = (scope: scope, x) =>
      Map.find_multi(scope.values, x)
      |> List.filter(~f=b => String.equal(b.label, x));
    let value_binding = (scope: scope, sibling, x) => {
      let written = TyVar.written(x);
      lookup(
        sibling,
        x,
        List.filter(Map.find_multi(scope.values, written), ~f=b =>
          String.equal(TyVar.written(b.name), written)
        ),
      );
    };
    let value = (~save=save_value, ~free=false, ~sibling=?, scope: scope, x) => {
      let written = TyVar.written(x);
      let target = free ? None : value_binding(scope, sibling, x);
      let label = Option.value_map(target, ~default=written, ~f=b => b.label);
      note(TyVar.of_written(label));
      let above =
        visible(scope, label)
        |> List.take_while(~f=b => !Option.exists(target, ~f=phys_equal(b)));
      resolve(above, target, label, save);
    };
    let parameters = (scope, p: TPat.t) => {
      let bs = List.map(TPat.tyvars_of(p), ~f=x => bind(x));
      /* A list of parameters must itself read as distinct names. */
      if (!write) {
        List.iter(bs, ~f=b =>
          if (Option.is_none(TyVar.as_written(b.name))
              && List.exists(bs, ~f=c =>
                   !TyVar.equal(b.name, c.name)
                   && String.equal(b.text, c.text)
                 )) {
            mark(b);
          }
        );
      };
      let scope = List.fold(bs, ~init=scope, ~f=add);
      let p =
        TPat.map_term(
          ~f_tpat=
            (go, p) =>
              switch (p.term) {
              /* A declaration is not a use under its later siblings. */
              | Var(x) =>
                List.find(bs, ~f=b => TyVar.equal(b.name, x))
                |> Option.value_map(~default=p, ~f=b =>
                     TPat.rename(TyVar.of_written(b.text), p)
                   )
              | _ => go(p)
              },
          p,
        );
      (scope, p, bs);
    };
    let binders = (scope, tp) => {
      let (inside, p, _) = parameters(scope, tp);
      (inside, p);
    };
    /* The head is in scope in the definition and below the item. The
       parameters belong to the definition alone. */
    /* The first equation supplies a forward name. A declaration already
       passed takes precedence, including its site before a value was copied. */
    let ahead = (~member, ~sibling=?, scope, heads) =>
      List.fold(List.rev(heads), ~init=scope, ~f=(scope, tp) =>
        switch (TPat.alias_head(tp)) {
        | Some((x, head, _)) =>
          add(
            scope,
            bind(~member, ~sibling?, ~site=TPat.declared_name(head, x), x),
          )
        | None => scope
        }
      ).
        types
      |> ref;
    let declaration =
        (
          ~member=?,
          ~sibling=?,
          ~definition=?,
          ~future=?,
          ~previous=false,
          scope,
          tp: TPat.t,
        ) => {
      let rec head = (tp: TPat.t) =>
        switch (tp.term) {
        | Var(x) =>
          let site = TPat.declared_name(tp, x);
          let b = bind(~member?, ~sibling?, ~definition?, ~site, x);
          let below = add(scope, b);
          let group =
            switch (future) {
            | Some(types) =>
              let group =
                add(
                  {
                    ...scope,
                    types: types^,
                  },
                  b,
                );
              types := group.types;
              group;
            | None => below
            };
          let inside = previous ? scope : group;
          (below, inside, TPat.rename(TyVar.of_written(b.text), tp));
        | Param(p, ps) =>
          let (below, inside, p) = head(p);
          let (inside, ps) = List.fold_map(ps, ~init=inside, ~f=binders);
          (
            below,
            inside,
            {
              ...tp,
              term: Param(p, ps),
            }: TPat.t,
          );
        | Nonrec(p) =>
          let (below, inside, p) = head(p);
          (
            below,
            inside,
            {
              ...tp,
              term: Nonrec(p),
            }: TPat.t,
          );
        | Parens(p) =>
          let (below, inside, p) = head(p);
          (
            below,
            inside,
            {
              ...tp,
              term: Parens(p),
            }: TPat.t,
          );
        | Tuple(_)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_) => (scope, scope, tp)
        };
      head(tp);
    };
    let outside = (member: saved, body) => {
      let body =
        List.fold(member.types, ~init=body, ~f=(body, (x, y)) =>
          Make.Exp.ty_alias(Make.TPat.var(y), x, body)
        );
      List.fold(member.values, ~init=body, ~f=(body, (x, y)) =>
        Make.Exp.let_(Make.Pat.var(y), Make.Exp.var(x), body)
      );
    };
    /* If the quantifier disappeared, a type already in scope would
       be read in its place. Outside a let, even a free name in a
       function header would have no binding. */
    let quantifier = (~outside=false, scope, p) =>
      if (List.exists(TPat.tyvars_of(p), ~f=x =>
            Map.mem(scope.types, TyVar.written(x))
          )) {
        keep(~exposed=false, p);
      } else if (outside) {
        keep(~exposed=true, p);
      };
    /* An unfinished module name binds nothing. Walk its annotations
       in the current scope. Taking it through a value pattern and back
       would lose the new spelling when there is no name to convert. */
    let module_binder = mp =>
      Option.is_some(MPat.name(mp))
      && Option.is_none(SugaredLet.detect(MPat.to_pat(mp)));
    let rec typ = (scope, t) =>
      T.map_term(~f_exp=exp(scope), ~f_typ=in_type(scope), t)
    and in_type = (scope, go, t: T.t): T.t =>
      if (TypWalk.is_long(written)) {
        let table = TypWalk.table_for([t], written);
        let before = Option.value(ObjectTable.find(table, t), ~default=[]);
        switch (
          List.find(before, ~f=((other, _)) =>
            written_alike(t, scope, other)
          )
        ) {
        | Some((_, found)) => found
        | None =>
          let found = type_in(scope, go, t);
          ObjectTable.set(table, t, [(scope, found), ...before]);
          found;
        };
      } else {
        type_in(scope, go, t);
      }
    and type_in = (scope, go, t: T.t): T.t =>
      if (!names(t)) {
        t;
      } else {
        let t = projection(t);
        let (term, wrap): (T.term, T.term => T.t) = T.unwrap_written(t);
        let under = (tp, body, make) => {
          let (inside, tp) = binders(scope, tp);
          wrap(make(tp, typ(inside, body)));
        };
        switch (term) {
        | Var(x) => wrap(Var(TyVar.of_written(use(scope, x))))
        | Rec(tp, body) => under(tp, body, (p, t) => Rec(p, t))
        | TypAbs(tp, body) => under(tp, body, (p, t) => TypAbs(p, t))
        | Poly(tp, body) =>
          under(
            tp,
            body,
            (p, t) => {
              quantifier(scope, p);
              Poly(p, t);
            },
          )
        /* A sum declares constructors. Only the payloads are types. */
        | Sum(_) => TypWalk.map_parts(typ(scope), t)
        /* In F@<F>(M).T the function and argument are values. Only
           the second F can be renamed by a type binder. */
        | Path(_) =>
          /* Protect a value where it is about to be captured. A
             selection like f(m).T can also contain a sibling f that
             has no meaning there. Only a signature, which has no
             value bindings, needs an alias for the type itself. */
          let outside = ref(None);
          let save = (member, x) =>
            if (member.signature) {
              outside := Some(member);
              x;
            } else {
              save_value(member, x);
            };
          let path =
            TypWalk.map_value_path(
              ~written=true,
              ~in_type=typ(scope),
              (go, p) =>
                switch (T.written_term(p)) {
                /* Statics resolves an application to a call and
                   selects the intermediate modules after reading. */
                | Path(Call(fn, arg)) =>
                  go(T.with_term(p, TypParamAp(fn, arg)))
                | Path(Select(left, ModuleStep, label)) =>
                  go(T.with_term(p, Path(Select(left, TypeStep, label))))
                | Var(x) =>
                  T.with_term(
                    p,
                    Var(TyVar.of_written(value(~save, scope, x))),
                  )
                | TypeMember({ root: ValueRoot(x), up }) =>
                  T.with_term(
                    p,
                    Var(
                      TyVar.of_written(
                        value(
                          ~save,
                          ~sibling=scope.depth - up,
                          scope,
                          TyVar.of_written(x),
                        ),
                      ),
                    ),
                  )
                | _ => go(p)
                },
              t,
            );
          switch (outside^) {
          | None => path
          | Some(member) =>
            wrap(Var(TyVar.of_written(save_type(member, path, "t"))))
          };
        | Sig(s) =>
          let member = empty(~signature=true, ());
          let result: TermBase.signature =
            switch (s) {
            | Open(items) =>
              let future =
                ahead(~member, scope, TermBase.signature_heads(items));
              Open(
                List.folding_map(
                  items,
                  ~init=scope,
                  ~f=signature(~member, ~future, ~sibling=None),
                ),
              );
            | Closed(items) =>
              /* In a closed signature only TypeMember refers to a sibling.
                 A plain variable, even one with the same spelling, refers
                 outside. [up] counts enclosing closed signatures. */
              let depth = scope.depth + 1;
              let local =
                ref({
                  ...scope,
                  depth,
                });
              let items = for_display(items);
              let heads = TermBase.signature_heads(ClosedSig.items(items));
              let future = ahead(~member, ~sibling=depth, local^, heads);
              let items =
                ClosedSig.map(
                  item => {
                    let (next, item) =
                      signature(
                        ~member,
                        ~future,
                        ~sibling=Some(depth),
                        local^,
                        item,
                      );
                    local := next;
                    item;
                  },
                  items,
                );
              refers(t) ? Open(ClosedSig.items(items)) : Closed(items);
            };
          List.fold(member.types, ~init=wrap(Sig(result)), ~f=(t, (x, y)) =>
            Make.Typ.typ_param_ap(Make.Typ.typ_abs(Make.TPat.var(y), t), x)
          );
        | TypeMember({ root: TypeRoot(x), up }) =>
          wrap(
            Var(
              TyVar.of_written(
                use(~sibling=scope.depth - up, scope, TyVar.of_written(x)),
              ),
            ),
          )
        | TypeMember({ root: ValueRoot(x), _ }) =>
          wrap(Var(TyVar.of_written(x)))
        | _ => go(t)
        };
      }
    and signature = (~member, ~future, ~sibling, scope, item: Sig.t) =>
      switch (item.term) {
      | SigType(tp, def) =>
        let (below, inside, tp) =
          declaration(
            ~member,
            ~future,
            ~sibling?,
            ~previous=Option.exists(def, ~f=TPat.in_previous_scope(tp)),
            scope,
            tp,
          );
        (
          below,
          {
            ...item,
            term: SigType(tp, Option.map(def, ~f=typ(inside))),
          }: Sig.t,
        );
      | _ =>
        let below =
          switch (Sig.declared_value(item)) {
          | None => scope
          | Some((x, id)) =>
            let site = TyVar.at(x, Binder(id));
            add_value(
              scope,
              bind(~member, ~sibling?, ~site, ~label=x, TyVar.of_written(x)),
            );
          };
        (
          below,
          Sig.map_term(~f_exp=exp(scope), ~f_typ=in_type(scope), item),
        );
      }
    and pattern =
        (~bound=ignore, ~ordinary=false, ~item=?, ~member=?, scope, p: Pat.t) => {
      let bs =
        Pat.map_bindings(
          p,
          ~f=(name, binder) => {
            let id =
              Option.value(
                IdTagged.place(binder),
                ~default=Pat.rep_id(binder),
              );
            let label =
              Option.value_map(item, ~default=name, ~f=item =>
                Mod.label(item, name)
              );
            note(TyVar.of_written(label));
            let b =
              bind(
                ~member?,
                ~label,
                ~site=TyVar.at(name, Binder(id)),
                TyVar.of_written(name),
              );
            /* Only a module binder can bind a capital name. In a
               parameter or fixpoint it would be a constructor pattern. */
            if (ordinary && Token.is_ctr(label) && !write) {
              mark(b);
            };
            b;
          },
        );
      bound(bs);
      let below = List.fold(bs, ~init=scope, ~f=add_value);
      let p =
        Pat.map_term(
          ~f_exp=exp(scope),
          ~f_typ=in_type(scope),
          ~f_pat=
            (go, p) =>
              switch (p.term) {
              | Var(x) => {
                  ...p,
                  term: Var(value(below, TyVar.of_written(x))),
                }
              | _ => go(p)
              },
          p,
        );
      (below, p);
    }
    and definition = (~item=?, ~member=?, scope, p, d) => {
      let alias = x =>
        switch (
          lookup(None, x, Map.find_multi(scope.types, TyVar.written(x)))
        ) {
        | Some(b) => b.definition
        | None => Option.bind(ctx, ~f=ctx => Ctx.lookup_alias(ctx, x))
        };
      let group =
        RecursiveBinding.possible(Pat.get_num_of_vars(p), d)
          ? Some(RecursiveBinding.group(~lookup=alias, p, d)) : None;
      let inside = ref(scope);
      let bound = bs =>
        Option.iter(group, ~f=g =>
          inside :=
            List.fold(bs, ~init=scope, ~f=(s, b) =>
              RecursiveBinding.binds(g, TyVar.written(b.name))
                ? add_value(s, b) : s
            )
        );
      let (below, p) = pattern(~bound, ~item?, ~member?, scope, p);
      let outer = {
        ...scope,
        in_definition: true,
      };
      let inner = {
        ...inside^,
        in_definition: true,
      };
      let d =
        E.map_term(
          ~f_typ=in_type(inner),
          ~f_exp=
            (go, e) =>
              Option.exists(group, ~f=g => RecursiveBinding.outside(g, e))
                ? expr(outer, e) : exp(~let_rhs=d, inner, go, e),
          d,
        );
      (below, p, d);
    }
    /* An elaborated constructor means its sum, even under a variable
       of that name. Reintroduce the sum just around that use. The
       payload arrow is the constructor's, not part of the declaration. */
    and constructor = (~apply=Fn.id, scope, x, schema, fn: E.t) => {
      let body = apply(fn);
      /* In the schema of a recursive family, the result is already
         an application of the family to its parameters. Name the
         family itself. A specialized value also needs its argument. */
      let rec family = (ty: T.t): (T.t, option(T.t)) =>
        switch (T.written_term(ty)) {
        | Poly(p, t) =>
          let (def, arg) = family(t);
          (Option.is_some(arg) ? def : Make.Typ.typ_abs(p, def), None);
        | Arrow(_, t) => family(t)
        | TypParamAp(fn, arg) =>
          switch (T.written_term(fn)) {
          | Rec(_) => (fn, Some(arg))
          /* Only a recursive callee exposes its argument separately here. */
          | _ => (ty, None)
          }
        | _ => (ty, None)
        };
      let (def, arg) = family(schema);
      let sum = head(def);
      let same = other => Equality.semantic.typ(sum, other);
      let restore = (~missing=false, ()) =>
        switch (T.written_term(sum)) {
        /* Only a sum that declares x is a spelling for it. In an
           unfinished term the constructor can carry a recovery type. */
        | Sum(entries)
            when Option.is_some(ConstructorMap.get_entry(x, entries)) =>
          if (!write) {
            if (missing) {
              unbound :=
                Map.update(
                  unbound^,
                  x,
                  ~f=
                    fun
                    /* Compare under the family and recursive binders.
                       Specializing the same family twice can freshen both. */
                    | None => Some(def)
                    | Some(Some(other))
                        when Equality.semantic.typ(def, other) =>
                      Some(other)
                    | Some(_) => {
                        changed := true;
                        None;
                      },
                );
            } else {
              changed := true;
            };
          };
          let def = typ(scope, def);
          let arg = Option.map(arg, ~f=typ(scope));
          let ambiguous = () =>
            Option.exists(Map.find(unbound^, x), ~f=Option.is_none);
          if (write && (!missing || ambiguous())) {
            /* The reference now belongs to this declaration. Do not
               bring its old schema into the new scope again. */
            let plain: E.t = {
              ...fn,
              term: Constructor(x, None),
            };
            let plain =
              Option.value_map(arg, ~default=plain, ~f=t =>
                Make.Exp.typ_ap(plain, t)
              );
            Make.Exp.ty_alias(
              Make.TPat.var(fresh("t")),
              def,
              apply(plain),
            );
          } else {
            body;
          };
        | _ => body
        };
      /* The result of a qualified constructor carries the declaring
         path, also after specialization. A bare constructor checked at a
         known sum can have the same type but need not be exported under
         that name (a later declaration may have reused it). */
      let selection = () => {
        let rec result = (~poly, t: T.t) =>
          switch (T.written_term(t)) {
          | Poly(_, body) => result(~poly=true, body)
          | Arrow(_, out) => result(~poly, out)
          | _ => (poly, t)
          };
        let (poly, t) = result(~poly=false, schema);
        /* Every value in the receiver must still denote its binder.
           A matching spelling alone may refer to a different module. */
        let missing = x =>
          Option.is_none(value_binding(scope, None, x))
          && !
               Option.exists(ctx, ~f=ctx =>
                 switch (Ctx.lookup_value(ctx, TyVar.written(x))) {
                 | Some(Variable(v)) => TyVar.equal(v.name, x)
                 | _ => false
                 }
               );
        List.find_map(IdTagged.called(t), ~f=(name: IdTagged.IdTag.called) =>
          switch (T.written_term(name.name)) {
          | Path(Select(owner, TypeStep, _))
              when Option.is_none(TypWalk.find_root(~f=missing, owner)) =>
            TypWalk.as_expression(
              ~root=x => value(scope, x),
              ~in_type=typ(scope),
              ~annotation=_ => IdTagged.IdTag.fresh(),
              owner,
            )
            |> Result.ok
            |> Option.map(~f=receiver => {
                 let dot: E.t = {
                   ...fn,
                   term: Dot(receiver, Make.Label.label(x)),
                 };
                 let dot =
                   poly
                     ? dot
                     : List.fold(name.args, ~init=dot, ~f=(e, t) =>
                         switch (T.written_term(t)) {
                         | Unknown(Internal) => e
                         | _ => Make.Exp.typ_ap(e, typ(scope, t))
                         }
                       );
                 apply(dot);
               })
          | _ => None
          }
        );
      };
      let selected =
        IdTagged.IdTag.selected(fn.annotation) ? selection() : None;
      switch (selected) {
      | Some(e) => e
      | None =>
        switch (visible(scope, x), ctx) {
        | ([b, ..._], _) =>
          Option.exists(b.definition, ~f=same) ? body : restore()
        | ([], None) => body
        | ([], Some(ctx)) =>
          /* Compare the family while it is still polymorphic. Two
             families can have all the same tags yet use a parameter
             differently, e.g. Some(a) and Some([a]). Only an evaluated
             constructor can already have specialized a payload. */
          switch (Ctx.lookup_value(ctx, x)) {
          /* A reader can supply the sum at a result. A definition
             must check on its own, before any uses of its name. */
          | None => restore(~missing=!scope.in_definition, ())
          | Some(Variable(_)) => restore()
          | Some(Constructor(v)) =>
            let declared =
              Option.bind(
                Ctx.result_head_name_of(v.typ),
                ~f=Ctx.lookup_alias(ctx),
              )
              |> Option.value_or_thunk(~default=() => fst(family(v.typ)));
            let known =
              switch (T.written_term(def), T.written_term(declared)) {
              | (Sum(entries), TypAbs(p, body)) =>
                switch (T.written_term(body)) {
                | Sum(known) =>
                  let parameters = TPat.tyvars_of(p);
                  ConstructorMap.equal(
                    (payload, formal: T.t) =>
                      switch (T.written_term(formal)) {
                      | Var(x)
                          when List.mem(parameters, x, ~equal=TyVar.equal) =>
                        true
                      /* Only a formal parameter can stand for an arbitrary payload. */
                      | _ => same_type(payload, formal)
                      },
                    entries,
                    known,
                  );
                /* Only a sum body permits comparison by constructor payload. */
                | _ => same_type(def, declared)
                }
              | _ => same_type(def, declared)
              };
            known ? body : restore();
          }
        }
      };
    }
    and exp = (~let_rhs=?, scope, go, e) =>
      E.program(
        ~enter,
        ~f_exp=ordinary(~let_rhs?),
        ~f_typ=in_type,
        scope,
        go,
        e,
      )
    and enter = (scope, e: E.t) => {
      let (term, wrap): (E.term, E.term => E.t) = IdTagged.unwrap(e);
      switch (term) {
      | Let(p, d, _) when Option.is_none(SugaredLet.detect(p)) =>
        let (below, p, d) = definition(scope, p, d);
        Some((below, (body => wrap(Let(p, d, body)))));
      | ModuleExp(mp, d, _) when module_binder(mp) =>
        let (below, p, d) = definition(scope, MPat.to_pat(mp), d);
        Some((
          below,
          (
            body =>
              wrap(
                ModuleExp(
                  Option.value(MPat.of_pat(p), ~default=mp),
                  d,
                  body,
                ),
              )
          ),
        ));
      | TyAlias(tp, def, _) =>
        let (below, inside, tp) =
          declaration(
            ~definition=def,
            ~previous=TPat.in_previous_scope(tp, def),
            scope,
            tp,
          );
        let member = empty();
        let below = constructors(below, member, def);
        Some((
          below,
          (
            body =>
              outside(member, wrap(TyAlias(tp, typ(inside, def), body)))
          ),
        ));
      | _ => None
      };
    }
    and ordinary = (~let_rhs=?, scope, go, e: E.t): E.t => {
      let (term, wrap): (E.term, E.term => E.t) = IdTagged.unwrap(e);
      let builtin = x => {
        let name = value(~free=true, scope, TyVar.of_written(x));
        String.equal(x, name) ? e : wrap(Var(name));
      };
      switch (term) {
      /* An elaborated list's element type has no spelling. It cannot
         make a name free in the text or require a change of binder. */
      | ListLit((xs, t)) =>
        wrap(ListLit((List.map(xs, ~f=expr(scope)), t)))
      | Cons(x, xs, t) => wrap(Cons(expr(scope, x), expr(scope, xs), t))
      | ListConcat(xs, ys, t) =>
        wrap(ListConcat(expr(scope, xs), expr(scope, ys), t))
      | Var(x) => wrap(Var(value(scope, TyVar.of_written(x))))
      | Constructor(x, Some(Some(ty))) => constructor(scope, x, ty, e)
      | TypAp({ term: Constructor(x, Some(Some(ty))), _ } as fn, arg) =>
        let arg = typ(scope, arg);
        constructor(~apply=fn => wrap(TypAp(fn, arg)), scope, x, ty, fn);
      /* An infinity can be spelled either by a builtin or by
         a literal. Use the latter where the name is taken. */
      | Atom(Float(f) as a)
          when
            Float.is_inf(f)
            && Map.mem(scope.values, Atom.to_literal(a))
            && Option.is_none(e.annotation.lexeme) =>
        let lexeme = Some(Float.ieee_negative(f) ? "-1e309" : "1e309");
        {
          ...e,
          annotation: {
            ...e.annotation,
            lexeme,
          },
        };
      /* Like a builtin function, NaN only has a name. */
      | Atom(Float(f)) when Float.is_nan(f) => builtin("nan")
      | BuiltinFun(x) => builtin(x)
      | Fun(p, body, ty, n) =>
        let (inside, p) = pattern(~ordinary=true, scope, p);
        wrap(
          Fun(p, expr(inside, body), Option.map(ty, ~f=typ(scope)), n),
        );
      | FixF(p, body, env) =>
        let (inside, p) = pattern(~ordinary=true, scope, p);
        wrap(FixF(p, expr(inside, body), env));
      | Forall(p, body) =>
        let (inside, p) = pattern(~ordinary=true, scope, p);
        wrap(Forall(p, expr(inside, body)));
      | Match(scrut, cases) =>
        let cases =
          List.map(
            cases,
            ~f=((p, body)) => {
              let (inside, p) = pattern(~ordinary=true, scope, p);
              (p, expr(inside, body));
            },
          );
        wrap(Match(expr(scope, scrut), cases));
      | TypFun(tp, body, n) =>
        let (inside, tp, bs) = parameters(scope, tp);
        let body = expr(inside, body);
        quantifier(
          ~outside=
            !Option.exists(let_rhs, ~f=phys_equal(e))
            && List.exists(bs, ~f=b => b.mentioned),
          scope,
          tp,
        );
        wrap(TypFun(tp, body, n));
      | Module(items) =>
        let member = empty();
        let inside = {
          ...scope,
          in_definition: true,
        };
        let heads = List.map(TermBase.module_equations(items), ~f=fst);
        let future = ahead(~member, inside, heads);
        let items =
          List.folding_map(items, ~init=inside, ~f=item(~member, ~future));
        outside(member, wrap(Module(items)));
      /* These read the constructors in them as text. With the declaration
         of one around it, the projector would have nothing to show. */
      | Projector({ kind: Card | Color, _ }, _) => e
      | _ => go(e)
      };
    }
    and expr = (~at_let=false, scope, e) =>
      E.map_term(
        ~f_exp=exp(~let_rhs=?Option.some_if(at_let, e), scope),
        ~f_typ=in_type(scope),
        e,
      )
    and item = (~member, ~future, scope, item: Mod.t) =>
      switch (item.term) {
      | ModVal(x, d) =>
        let name = TyVar.at(x, PathRoot(Mod.rep_id(item)));
        let site =
          Option.map(IdTagged.place(item), ~f=id =>
            TyVar.at(x, Binder(id))
          );
        let below = add_value(scope, bind(~member, ~site?, ~label=x, name));
        let inside = RecursiveBinding.possible(Some(1), d) ? below : scope;
        (below, Mod.with_def(item, expr(~at_let=true, inside, d)));
      | ModLet(p, d)
      | ModRenamed(_, p, d) when Option.is_none(SugaredLet.detect(p)) =>
        let (below, p, d) = definition(~item, ~member, scope, p, d);
        (
          below,
          {
            ...item,
            term: ModLet(p, d),
          }: Mod.t,
        );
      | ModuleMod(mp, d) when module_binder(mp) =>
        let (below, p, d) =
          definition(~item, ~member, scope, MPat.to_pat(mp), d);
        (
          below,
          {
            ...item,
            term: ModuleMod(Option.value(MPat.of_pat(p), ~default=mp), d),
          }: Mod.t,
        );
      | ModType(tp, def) =>
        let (below, inside, tp) =
          declaration(
            ~member,
            ~future,
            ~definition=def,
            ~previous=TPat.in_previous_scope(tp, def),
            scope,
            tp,
          );
        let below = constructors(below, member, def);
        (
          below,
          {
            ...item,
            term: ModType(tp, typ(inside, def)),
          }: Mod.t,
        );
      | _ => (
          scope,
          Mod.map_term(~f_exp=exp(scope), ~f_typ=in_type(scope), item),
        )
      };
    let scope = {
      types: String.Map.empty,
      values: String.Map.empty,
      depth: 0,
      in_definition: false,
    };
    TermBase.Any.map_term(~f_exp=exp(scope), ~f_typ=in_type(scope), any);
  };
  let first = walk(~write=false, ~number=TyVar.written);
  changed^
    ? walk(~write=true, ~number=TyVar.written_apart(variables^)) : first;
};

let typ = t =>
  switch (apart(Typ(t))) {
  | Typ(t) => t
  | _ => assert(false)
  };
