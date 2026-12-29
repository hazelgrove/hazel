module T = TermBase.Typ;
module E = TermBase.Exp;

module Make = IdTagged.FreshGrammar;

/* Names to take outside a signature or module that would capture them. */
type saved = {mutable types: list((string, string))};
let empty = () => { types: [] };

type binding = {
  name: TyVar.t,
  site: option(TyVar.t),
  sibling: option(int),
  member: option(saved),
  change: ref(bool),
  text: string,
};
type scope = {
  types: String.Map.t(list(binding)),
  depth: int,
};

/* A type without names prints as it stands. It can be shared in more
   places than we can afford to visit. */
let names =
  TypWalk.somewhere((ty: T.t) =>
    TermBase.holds_other_terms(ty)
    || (
      switch (ty.term) {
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
  TypWalk.somewhere(~in_names=true, ~in_proofs=true, (ty: T.t) =>
    switch (ty.term) {
    | TypeMember(_) => true
    | _ => false
    }
  );

let apart = (any: TermBase.Any.t) => {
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
  let mark = b => {
    b.change := true;
    changed := true;
  };
  /* One scope walk. Discover clashes, then replay the same choices if
     any spellings changed. A later use can change an earlier binder. */
  let walk = (~write, ~number) => {
    let note = x =>
      if (!write) {
        variables := [x, ...variables^];
      };
    let bind = (~member=?, ~sibling=?, ~site=?, name) => {
      note(name);
      Option.iter(site, ~f=note);
      let change =
        if (write) {
          Queue.dequeue_exn(choices);
        } else {
          let choice = ref(false);
          Queue.enqueue(choices, choice);
          choice;
        };
      let text = change^ ? number(name) : TyVar.written(name);
      {
        name,
        member,
        site,
        sibling,
        change,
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
    let save_type = (saved: saved, x) =>
      switch (List.Assoc.find(saved.types, x, ~equal=String.equal)) {
      | Some(y) => y
      | None =>
        let y = fresh(Var.next_name(x));
        saved.types = [(x, y), ...saved.types];
        y;
      };
    let use = (~sibling=?, scope, x) => {
      note(x);
      let matches = b =>
        switch (sibling, b.sibling) {
        | (Some(d), Some(d2)) => d == d2
        | (None, None) =>
          TyVar.equal(x, b.name) || Option.exists(b.site, ~f=TyVar.equal(x))
        | _ => false
        };
      let name = TyVar.written(x);
      let same = Map.find_multi(scope.types, name);
      let (above, rest) = List.split_while(same, ~f=b => !matches(b));
      resolve(above, List.hd(rest), name, save_type);
    };
    let binders = (scope, p: TPat.t) => {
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
              | Var(x) => TPat.rename(TyVar.of_written(use(scope, x)), p)
              | _ => go(p)
              },
          p,
        );
      (scope, p);
    };
    /* The head is in scope in the definition and below the item. The
       parameters belong to the definition alone. */
    let declaration = (~member=?, ~sibling=?, scope, tp: TPat.t) => {
      let rec head = (tp: TPat.t) =>
        switch (tp.term) {
        | Var(x) =>
          let site = TyVar.named_at(x, TPat.rep_id(tp));
          let b = bind(~member?, ~sibling?, ~site, x);
          let below = add(scope, b);
          (below, below, TPat.rename(TyVar.of_written(b.text), tp));
        | Param(p, ps) =>
          let (below, _, p) = head(p);
          let (inside, ps) = List.fold_map(ps, ~init=below, ~f=binders);
          (
            below,
            inside,
            {
              ...tp,
              term: Param(p, ps),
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
        | _ => (scope, scope, tp)
        };
      head(tp);
    };
    let rec typ = (scope, t) =>
      T.map_term(~f_exp=exp(scope), ~f_typ=in_type(scope), t)
    and in_type = (scope, go, t: T.t): T.t =>
      if (!names(t)) {
        t;
      } else {
        let (term, wrap): (T.term, T.term => T.t) = IdTagged.unwrap(t);
        let under = (tp, body, make) => {
          let (inside, tp) = binders(scope, tp);
          wrap(make(tp, typ(inside, body)));
        };
        switch (term) {
        | Var(x) => wrap(Var(TyVar.of_written(use(scope, x))))
        | Rec(tp, body) => under(tp, body, (p, t) => Rec(p, t))
        | TypAbs(tp, body) => under(tp, body, (p, t) => TypAbs(p, t))
        | Poly(tp, body) => under(tp, body, (p, t) => Poly(p, t))
        /* A sum declares constructors. Only the payloads are types. */
        | Sum(_) => TypWalk.map_parts(typ(scope), t)
        /* In F@<F>(M).T the function and argument are values. Only
           the second F can be renamed by a type binder. */
        | Path(_) =>
          TypWalk.map_value_path(
            ~written=true,
            ~in_type=typ(scope),
            (go, p) =>
              switch (p.term) {
              | Var(x) => {
                  ...p,
                  term: Var(TyVar.of_written(TyVar.written(x))),
                }
              | TypeMember({ root: ValueRoot(x), _ }) => {
                  ...p,
                  term: Var(TyVar.of_written(x)),
                }
              | _ => go(p)
              },
            t,
          )
        | Sig(s) =>
          let member = empty();
          let result: TermBase.signature =
            switch (s) {
            | Open(items) =>
              Open(
                List.folding_map(
                  items,
                  ~init=scope,
                  ~f=signature(~member, ~sibling=None),
                ),
              )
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
              let items =
                ClosedSig.map(
                  item => {
                    let (next, item) =
                      signature(~member, ~sibling=Some(depth), local^, item);
                    local := next;
                    item;
                  },
                  items,
                );
              refers(t) ? Open(ClosedSig.items(items)) : Closed(items);
            };
          List.fold(member.types, ~init=wrap(Sig(result)), ~f=(t, (x, y)) =>
            Make.Typ.typ_param_ap(
              Make.Typ.typ_abs(Make.TPat.var(y), t),
              Make.Typ.var(x),
            )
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
    and signature = (~member, ~sibling, scope, item: Sig.t) =>
      switch (item.term) {
      | SigType(tp, def) =>
        let (below, inside, tp) = declaration(~member, ~sibling?, scope, tp);
        (
          below,
          {
            ...item,
            term: SigType(tp, Option.map(def, ~f=typ(inside))),
          }: Sig.t,
        );
      | _ => (
          scope,
          Sig.map_term(~f_exp=exp(scope), ~f_typ=in_type(scope), item),
        )
      }
    and exp = (scope, go, e: E.t): E.t => {
      let (term, wrap): (E.term, E.term => E.t) = IdTagged.unwrap(e);
      switch (term) {
      | TypFun(tp, body, n) =>
        let (inside, tp) = binders(scope, tp);
        wrap(TypFun(tp, expr(inside, body), n));
      | TyAlias(tp, def, body) =>
        let (below, inside, tp) = declaration(scope, tp);
        wrap(TyAlias(tp, typ(inside, def), expr(below, body)));
      | Module(items) =>
        let member = empty();
        let items = List.folding_map(items, ~init=scope, ~f=item(~member));
        List.fold(
          member.types, ~init=wrap(Module(items)), ~f=(body, (x, y)) =>
          Make.Exp.ty_alias(Make.TPat.var(y), Make.Typ.var(x), body)
        );
      | _ => go(e)
      };
    }
    and expr = (scope, e) =>
      E.map_term(~f_exp=exp(scope), ~f_typ=in_type(scope), e)
    and item = (~member, scope, item: Mod.t) =>
      switch (item.term) {
      | ModType(tp, def) =>
        let (below, inside, tp) = declaration(~member, scope, tp);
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
      depth: 0,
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
