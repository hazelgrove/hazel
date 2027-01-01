/* Choose spellings for names and limit the size of displayed types. */

open Util;
open TypSyntax;
open TypSubstitution;
open TypBinding;

type shown_var = {
  var: TyVar.t,
  written: string,
  tag: option(string),
  site: option(Id.t),
};

/* A type variable where it occurs in a type being shown. */
type var_occurrence = {
  node: Id.t,
  var: TyVar.t,
  /* The id it is bound under there, a binder's being its own node's. None
     when nothing binds it. */
  bound_at: option(Id.t),
  /* Where to look its name up in the program, if anywhere. None for one that a
     `poly` in the type binds: its name is arbitrary, and stands for no place. */
  written_at: option(Id.t),
  /* Whether nothing in the type binds it. */
  from_outside: bool,
  /* Whether its written name, read there, means another binding. */
  shadowed: bool,
};

/* [ty] with each reference to a sibling member (`this.T`) as the variable the
   member's declaration binds, so that showing and printing, which may rename
   that binder, or tag it, treat the reference as the mention it reads as; so
   with a path from a type member (`this.T.a`) or into a sibling module
   (`this.I.T`), whose name is that of its pattern. [scopes]: the members of the
   signatures around [ty], the innermost first. */
let members_as_vars =
    (~scopes: list(list((Grammar.member_root, TyVar.t)))=[], ty: t): t => {
  let rec in_scopes =
          (scopes: list(list((Grammar.member_root, TyVar.t)))): (t => t) => {
    let visits = TypWalk.visits();
    ty =>
      if (TypWalk.member_depth(ty) < 0) {
        ty;
      } else {
        map_term(
          ~f_typ=
            (continue, ty) =>
              TypWalk.visit(
                visits,
                ty,
                () => {
                  let (term, rewrap) = unwrap_written(ty);
                  switch (term) {
                  | TypeMember({ up, root } as member) =>
                    let mention =
                      List.nth(scopes, up)
                      |> Option.bind(
                           ~f=
                             List.Assoc.find(
                               ~equal=Grammar.equal_member_root,
                               _,
                               root,
                             ),
                         )
                      |> Option.map(~f=x => Var(x) |> temp);
                    written_term(
                      Option.value_or_thunk(mention, ~default=() =>
                        member_as_written(~id=rep_id(ty), member)
                      ),
                    )
                    |> rewrap;
                  | Sig(Closed(items)) =>
                    let declared =
                      List.filter_map(
                        ClosedSig.items(items), ~f=(item: Sig.t) =>
                        switch (item.term) {
                        | SigType(tp, _) =>
                          TPat.alias_head(tp)
                          |> Option.map(~f=((x, _, _)) =>
                               (Grammar.TypeRoot(TyVar.written(x)), x)
                             )
                        | SigLet(_)
                        | SigModule(_) =>
                          Sig.declared_value(item)
                          |> Option.map(~f=((name, id)) =>
                               (
                                 Grammar.ValueRoot(name),
                                 TyVar.at(name, Binder(id)),
                               )
                             )
                        | SigHole(_)
                        | Invalid(_)
                        | EmptyHole
                        | MultiHole(_) => None
                        }
                      );
                    let inside = in_scopes([declared, ...scopes]);
                    /* Its items name each other now, as in one that is
                       written. */
                    Sig(
                      Open(
                        List.map(
                          ClosedSig.items(items),
                          ~f=Sig.map_typ(inside),
                        ),
                      ),
                    )
                    |> rewrap;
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
                  | Prod(_)
                  | Rec(_)
                  | Poly(_)
                  | TypAbs(_)
                  | TypParamAp(_)
                  | TypTuple(_)
                  | Path(_)
                  | ProdProjection(_)
                  | ProdExtension(_) => continue(ty)
                  };
                },
              ),
          ty,
        );
      };
  };
  in_scopes(scopes, ty);
};

let members_as_written = (ty: t) => members_as_vars(ty);

let read_in = (~as_root: bool, ctx: Ctx.t, x: TyVar.t): option(TyVar.t) =>
  as_root
    ? Ctx.lookup_module_root(ctx, TyVar.written(x))
      |> Option.map(~f=(v: Ctx.var_entry) => v.name)
    : Ctx.lookup_tvar_as_written(ctx, TyVar.written(x));

let bind_alias = (~forward, ctx, tp, def) => {
  let (head, params) = head_and_params(tp);
  let below = bind_binders(ctx, TPat.binders_of(head));
  let inner =
    Option.exists(def, ~f=TPat.in_previous_scope(tp))
      ? ctx : forward(below);
  (bind_binders(inner, List.concat_map(params, ~f=TPat.binders_of)), below);
};

/* The type variables of a type that is shown together with [tys] where [ctx] is
   in scope, all in the form they are displayed in. */
let occurrences_among =
    (outside: Ctx.t, tys: list(t)): (t => list(var_occurrence)) => {
  let same_written = (x, y) =>
    String.equal(TyVar.written(x), TyVar.written(y));
  let unbound_in = ty =>
    List.filter(free_vars(ty), ~f=x => !is_bound(outside, x));
  /* The names that a written binder gives and nothing in scope does, in all the
     types. That of a `poly` which nobody wrote and which is left out is read
     in its own type alone: the `a` of another such type is another. */
  let unbound_in_all =
    List.concat_map(tys, ~f=unbound_in)
    |> List.filter(~f=x =>
         switch (TyVar.site(x)) {
         | Some(Binder(id) | PathRoot(id)) => !Id.is_implicit(id)
         | Some(Builtin)
         | None => false
         }
       );
  /* Whether x's written name, read where ctx is in scope, means x. Of the
     names nothing binds that share a written name, the one written as is
     means itself. */
  let reads_as_itself = (~as_root, ~unbound, ctx: Ctx.t, x) => {
    /* What the name means there, or, if it means nothing, as that of an
       implicit `typfun` nobody can name, the latest it is short for. */
    let in_term =
      as_root
        ? None : Ctx.lookup_in_term(ctx, TyVar.of_written(TyVar.written(x)));
    switch (Option.first_some(in_term, read_in(~as_root, ctx, x))) {
    | Some(y) => TyVar.equal(x, y)
    | None =>
      Option.is_some(TyVar.as_written(x))
      || !
           List.exists(unbound, ~f=y =>
             !TyVar.equal(y, x) && same_written(x, y)
           )
    };
  };
  let binders = (tp: TPat.t): list(var_occurrence) =>
    List.filter_map(TPat.binders_of(tp), ~f=b =>
      TPat.tyvar_of_utpat(b)
      |> Option.map(~f=var =>
           {
             node: TPat.rep_id(TPat.unwrap_parens(b)),
             var,
             bound_at: Some(TPat.rep_id(b)),
             written_at: TPat.place_of_name(b),
             from_outside: false,
             shadowed: false,
           }
         )
    );
  let bind = (ctx, tp: TPat.t) => bind_binders(ctx, TPat.binders_of(tp));
  /* What the `poly` of these binders binds stands for no place. */
  let quantified = (tp: TPat.t, found: list(var_occurrence)) => {
    let ids = List.map(TPat.binders_of(tp), ~f=TPat.rep_id);
    List.map(found, ~f=occurrence =>
      !occurrence.from_outside
      && Option.exists(
           occurrence.bound_at,
           ~f=List.mem(ids, ~equal=Id.equal),
         )
        ? {
          ...occurrence,
          written_at: None,
        }
        : occurrence
    );
  };
  /* The type variables of [ty], read where ctx is in scope. */
  let rec occurrences =
          (~unbound: list(TyVar.t), ~as_root=false, ctx: Ctx.t, ty: t)
          : list(var_occurrence) => {
    let occurrences = occurrences(~unbound);
    let in_decl = in_decl(~unbound);
    switch (written_term(ty)) {
    | Var(var) =>
      let (bound_at, written_at, from_outside) =
        switch (Ctx.newest_tvar_or_var(ctx, var)) {
        | Some(`TVar(entry)) => (
            Some(entry.id),
            entry.written_at,
            Option.exists(
              Ctx.lookup_tvar_entry(outside, var),
              ~f=phys_equal(entry),
            ),
          )
        | Some(`Var(entry)) => (
            Some(entry.id),
            IdTagged.place_of_id(entry.id),
            Option.exists(
              Ctx.lookup_var_named(outside, var),
              ~f=phys_equal(entry),
            ),
          )
        | None => (None, None, true)
        };
      [
        {
          node: rep_id(ty),
          var,
          bound_at,
          written_at,
          from_outside,
          shadowed: !reads_as_itself(~unbound, ~as_root, ctx, var),
        },
      ];
    | TypeMember(_)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Deferral
    | Label(_) => []
    | Poly(tp, body) =>
      quantified(tp, binders(tp) @ occurrences(bind(ctx, tp), body))
    | Rec(tp, body)
    | TypAbs(tp, body) => binders(tp) @ occurrences(bind(ctx, tp), body)
    | Parens(ty)
    | Projector(_, ty) => occurrences(~as_root, ctx, ty)
    | Path(Select(ty, _, _)) => occurrences(~as_root=true, ctx, ty)
    | ProdProjection(ty, _) => occurrences(ctx, ty)
    | Path(Literal(_) | This) => []
    /* Shown as a shadowed name is: no one can write it. */
    | Path(Hidden({ name, thing, _ })) =>
      let bound_at =
        switch (TyVar.site(name)) {
        | Some(Binder(id)) => Some(id)
        | Some(Builtin | PathRoot(_))
        | None => None
        };
      [
        {
          node: rep_id(ty),
          var: name,
          bound_at,
          written_at: Option.bind(bound_at, ~f=IdTagged.place_of_id),
          from_outside: false,
          /* `[·]` is no name. */
          shadowed: !Thing.equal(thing, Some_hidden),
        },
      ];
    | Path(Call(p, x)) =>
      occurrences(~as_root=true, ctx, p) @ occurrences(~as_root=true, ctx, x)
    | Path(Instantiate(p, t) | Narrow(p, t)) =>
      occurrences(~as_root=true, ctx, p) @ occurrences(ctx, t)
    | List(ty) => occurrences(ctx, ty)
    | ProdExtension(t1, t2)
    | Arrow(t1, t2)
    | TypParamAp(t1, t2) => occurrences(ctx, t1) @ occurrences(ctx, t2)
    | Sum(sm) => ConstructorMap.free_variables(occurrences(ctx), sm)
    | Prod(tys) =>
      List.concat_map(tys, ~f=entry =>
        occurrences(~as_root, ctx, TupleEntry.value(entry))
      )
    | TypTuple(tys) => List.concat_map(tys, ~f=occurrences(ctx))
    | Sig(s) =>
      let ahead = forward_scope(TermBase.signature_heads(Sig.items(s)));
      List.folding_map(
        Sig.items(s),
        ~init=ctx,
        ~f=(ctx, item) => {
          let of_type = Option.to_list(Sig.typ_of_item(item));
          switch (item.term) {
          | SigType(tp, def) => in_decl(~ahead, ctx, tp, def)
          | SigLet(_)
          | SigModule(_) => (
              bind_sig_item(ctx, item),
              List.concat_map(of_type, ~f=occurrences(ctx)),
            )
          | Invalid(_)
          | EmptyHole
          | SigHole(_)
          | MultiHole(_) => (
              ctx,
              List.concat_map(of_type, ~f=occurrences(ctx)),
            )
          };
        },
      )
      |> List.concat;
    };
  }
  /* Those of `type tp = def`, and ctx below it. */
  and in_decl = (~unbound, ~ahead, ctx, tp, def) => {
    let (head, params) = head_and_params(tp);
    let forward = c => Option.value_map(def, ~default=c, ~f=ahead(c));
    let (ctx_def, below) = bind_alias(~forward, ctx, tp, def);
    (
      below,
      List.concat_map([head, ...params], ~f=binders)
      @ List.concat_map(
          Option.to_list(def),
          ~f=occurrences(~unbound, ctx_def),
        ),
    );
  };
  ty => {
    let ty = members_as_vars(ty);
    let found =
      occurrences(~unbound=unbound_in(ty) @ unbound_in_all, outside, ty);
    /* One that nothing binds is read as quantified around the type. Where a
       binder in it shadows it somewhere it has primes, and so it has them
       everywhere: `a' -> (poly a -> (a', a))`. */
    let shadowed =
      List.filter_map(found, ~f=({ var, bound_at, shadowed, _ }) =>
        Option.some_if(shadowed && Option.is_none(bound_at), var)
      );
    List.is_empty(shadowed)
      ? found
      : List.map(found, ~f=occurrence =>
          Option.is_none(occurrence.bound_at)
          && List.mem(shadowed, occurrence.var, ~equal=TyVar.equal)
            ? {
              ...occurrence,
              shadowed: true,
            }
            : occurrence
        );
  };
};

/* A variable, and the id that it is bound under. */
type binding = (TyVar.t, option(Id.t));

/* The tags of shadowed bindings that have no site. */
type primes = {
  /* By the written name of the variable. */
  tags: String.Map.t(list((binding, string))),
  /* The names with their tags. */
  given: String.Set.t,
};

/* What tells the variables apart in types that are shown near each other. Each
   part is found when it is first needed, and once for all of them. */
type names = {
  /* The names in the types and in ctx, which none with primes may be. */
  taken: Lazy.t(String.Set.t),
  /* The primes of what the types do not bind themselves. */
  primes: Lazy.t(primes),
  /* The variables with tags, by the places that the tags show. */
  tagged: Lazy.t(Id.Map.t(list(TyVar.t))),
  site_tag: Lazy.t((TyVar.t, Id.t) => string),
};

let binding_of = ({ var, bound_at, _ }: var_occurrence): binding => (
  var,
  bound_at,
);

let find_primes = (primes: primes, (x, id): binding): option(string) =>
  Option.bind(Map.find(primes.tags, TyVar.written(x)), ~f=tags =>
    List.Assoc.find(tags, (x, id), ~equal=((x, id), (x', id')) =>
      TyVar.equal(x, x') && Option.equal(Id.equal, id, id')
    )
  );

/* [primes], and those of each of these occurrences that has none yet and is
   shadowed and written nowhere, [site] giving the place of each. */
let add_primes =
    (
      ~taken: string => bool,
      ~site: Id.t => option(Id.t),
      primes: primes,
      occurrences: list(var_occurrence),
    )
    : primes =>
  List.fold(
    occurrences,
    ~init=primes,
    ~f=(primes, occurrence) => {
      let binding = binding_of(occurrence);
      if (!occurrence.shadowed
          || Option.is_some(Option.bind(occurrence.written_at, ~f=site))
          || Option.is_some(find_primes(primes, binding))) {
        primes;
      } else {
        let written = TyVar.written(occurrence.var);
        let rec free_tag = tag =>
          taken(written ++ tag) || Set.mem(primes.given, written ++ tag)
            ? free_tag(tag ++ "'") : tag;
        let tag = free_tag("'");
        {
          tags:
            Map.add_multi(primes.tags, ~key=written, ~data=(binding, tag)),
          given: Set.add(primes.given, written ++ tag),
        };
      };
    },
  );

let has_tag = (tagged: Id.Map.t(list(TyVar.t)), x: TyVar.t, id: Id.t): bool =>
  Id.Map.find(tagged, id)
  |> Option.exists(~f=List.mem(~equal=TyVar.equal, _, x));

/* A tag shows the start of its site's id: three characters, or as many
   more as tell apart the sites tagged under one written name. Two variables can
   have one site: those of two `typfun`s that were inserted for one `poly`, one
   in the other. The second has its number after the id, `a~441/2`. */
let tag_of_sites =
    (tagged: Id.Map.t(list(TyVar.t))): ((TyVar.t, Id.t) => string) => {
  let start = (len, id) => String.prefix(Id.to_string(id), len);
  let tells_apart = len =>
    !
      List.contains_dup(
        List.concat_map(Id.Map.to_alist(tagged), ~f=((id, xs)) =>
          List.map(xs, ~f=TyVar.written)
          |> List.dedup_and_sort(~compare=String.compare)
          |> List.map(~f=written => written ++ "~" ++ start(len, id))
        ),
        ~compare=String.compare,
      );
  let rec from = len => tells_apart(len) ? len : from(len + 1);
  let start = start(from(3));
  (x, id) => {
    let earlier =
      Id.Map.find(tagged, id)
      |> Option.bind(~f=List.findi(~f=(_, y) => TyVar.equal(x, y)))
      |> Option.value_map(~default=0, ~f=fst);
    start(id) ++ (earlier == 0 ? "" : "/" ++ Int.to_string(earlier + 1));
  };
};

let no_names: names = {
  taken: lazy(String.Set.empty),
  primes:
    lazy({
      tags: String.Map.empty,
      given: String.Set.empty,
    }),
  tagged: lazy(Id.Map.empty),
  site_tag: lazy(tag_of_sites(Id.Map.empty)),
};

/* The names of types with these occurrences where [ctx] is in scope, which are
   shown near those of [beside]. */
let names_of_occurrences =
    (~beside: names, ctx: Ctx.t, occurrences: Lazy.t(list(var_occurrence)))
    : names => {
  let taken =
    lazy({
      let of_ctx =
        List.filter_map(
          ctx.entries,
          ~f=
            fun
            | Ctx.TVarEntry({ name, _ }) => Some(TyVar.written(name))
            | VarEntry(_)
            | ConstructorEntry(_)
            | TheoremEntry(_)
            | LivelitEntry(_) => None,
        );
      let of_types =
        List.map(Lazy.force(occurrences), ~f=({ var, _ }) =>
          TyVar.written(var)
        );
      List.fold(
        of_ctx @ of_types,
        ~init=Lazy.force(beside.taken),
        ~f=Set.add,
      );
    });
  let own_tagged =
    lazy(
      List.filter_map(
        Lazy.force(occurrences), ~f=({ var, written_at, shadowed, _ }) =>
        Option.filter(written_at, ~f=_ => shadowed)
        |> Option.map(~f=id => (id, var))
      )
    );
  let tagged =
    lazy(
      List.fold(
        Lazy.force(own_tagged),
        ~init=Lazy.force(beside.tagged),
        ~f=(tagged, (id, x)) =>
        has_tag(tagged, x, id)
          ? tagged
          : Id.Map.update(tagged, id, ~f=xs =>
              Option.value(xs, ~default=[]) @ [x]
            )
      )
    );
  {
    taken,
    /* What a type does not bind itself is one variable in all the types. A
       binder in a type is not: its id can have been lost, and then differs each
       time it is shown (minted). What ctx binds before what nothing does. */
    primes:
      lazy({
        let (of_ctx, free) =
          List.filter(Lazy.force(occurrences), ~f=o => o.from_outside)
          |> List.partition_tf(~f=({ bound_at, _ }) =>
               Option.is_some(bound_at)
             );
        add_primes(
          ~taken=name => Set.mem(Lazy.force(taken), name),
          ~site=Option.some,
          Lazy.force(beside.primes),
          of_ctx @ free,
        );
      }),
    tagged,
    site_tag:
      lazy(
        List.for_all(Lazy.force(own_tagged), ~f=((id, x)) =>
          has_tag(Lazy.force(beside.tagged), x, id)
        )
          ? Lazy.force(beside.site_tag) : tag_of_sites(Lazy.force(tagged))
      ),
  };
};

/* show_vars_in, for types in the form they are displayed in. */
let show_vars_in_displayed =
    (~ctx: Ctx.t, ~beside: names, tys: list(t))
    : (t => (t, Id.Map.t(shown_var))) => {
  let occurrences = occurrences_among(ctx, tys);
  let names =
    names_of_occurrences(
      ~beside,
      ctx,
      lazy(List.concat_map(tys, ~f=occurrences)),
    );
  /* How each of a type's variables shows, [site] giving the place that an id in
     the type stands for. */
  let show =
      (~site: Id.t => option(Id.t), occurrences: list(var_occurrence))
      : list((Id.t, shown_var)) => {
    let taken = name =>
      Set.mem(Lazy.force(names.taken), name)
      || List.exists(occurrences, ~f=({ var, _ }) =>
           String.equal(TyVar.written(var), name)
         );
    /* First those that all the types share, so that they have the same tag in
       each and no two have one, and then those of this type's own binders. */
    let primes =
      lazy(add_primes(~taken, ~site, Lazy.force(names.primes), occurrences));
    List.map(
      occurrences,
      ~f=occurrence => {
        let site = Option.bind(occurrence.written_at, ~f=site);
        (
          occurrence.node,
          {
            var: occurrence.var,
            written: TyVar.written(occurrence.var),
            tag:
              switch (occurrence.shadowed, site) {
              | (false, Some(_) | None) => None
              | (true, Some(id)) =>
                Some("~" ++ Lazy.force(names.site_tag, occurrence.var, id))
              | (true, None) =>
                find_primes(Lazy.force(primes), binding_of(occurrence))
              },
            site,
          },
        );
      },
    );
  };
  ty => {
    let minted = ref(Id.Set.empty);
    let f
        :
            'a.
            (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) =>
            IdTagged.t('a)
           =
        (continue, node) => {
      let replaced = IdTagged.replace_temp(node);
      if (IdTagged.is_temp(node)) {
        minted := Id.Set.add(minted^, IdTagged.rep_id(replaced));
      };
      continue(replaced);
    };
    let visit = Grammar.map_written(f);
    let (ty, repeats) =
      map_term(
        ~f_exp=f,
        ~f_pat=f,
        ~f_typ=visit,
        ~f_tpat=f,
        ~f_rul=f,
        ~f_hyp=f,
        ~f_label=f,
        ~f_eq=IdTagged.IdTag.replace_temp,
        ty,
      )
      /* Members are told apart by the ids of their names, and what a mention
         of one is made of has no ids. */
      |> members_as_vars
      |> map_term(
           ~f_typ=(go, t) => visit(go, WrittenNames.projection(t)),
           ~f_label=f,
         )
      |> uniquify_ids;
    /* A repeated binder's site is that of the binder it repeats. */
    let site = id => {
      let id = Option.value(Id.Map.find(repeats, id), ~default=id);
      Option.some_if(!Id.Set.mem(minted^, id), id);
    };
    (ty, Id.Map.of_list(show(~site, occurrences(ty))));
  };
};

/* The variable a type is, if it is one. */
let var_of = (ty: t): option(TyVar.t) =>
  switch (written_term(ty)) {
  | Var(x) => Some(x)
  | TypeMember(_)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Deferral
  | Label(_)
  | Rec(_)
  | Poly(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Parens(_)
  | Projector(_)
  | List(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Arrow(_)
  | Sum(_)
  | Prod(_)
  | Sig(_) => None
  };

let written_apart = WrittenNames.typ;

/* Beta-reduce the type-level application `fn(arg)` when `fn` is a type
   function (looking through parens and projectors, so a folded callee
   applies as a parenthesized one does). A multi-binder
   `abs a, b -> body` takes a `TypTuple` of matching arity in one step; a
   single binder takes `arg` as is. A type hole applied to arguments (`?(Int)`) is a hole, as
   an applied expression hole `?(1)` is: a hole may stand for a type
   function of any kind. None when `fn` is not a type function or the
   arity does not match (an ill-kinded application, which statics marks,
   stays stuck). An application with deferred slots (`T(String, _)`) is a
   type function of those slots, so it steps to that function
   (`TypDeferral.expand`) whatever its callee; and as a callee it applies
   as that function, so `Either(Int, _)(Bool)` steps to
   `Either(Int, Bool)`. */
let rec beta = (fn: t, arg: t): option(t) =>
  switch (written_term(fn)) {
  | Parens(fn)
  | Projector(_, fn) => beta(fn, arg)
  | Unknown(_) => Some(fn)
  | TypAbs(p, body) when !TypDeferral.has_deferral(arg) =>
    switch (TPat.binders_of(p), TypDeferral.slots(arg)) {
    | ([_], [arg]) => Some(subst(arg, p, body))
    | (binders, args) =>
      List.length(binders) == List.length(args)
        ? Some(subst_many(args, binders, body)) : None
    }
  | TypParamAp(f, a) when !TypDeferral.has_deferral(arg) =>
    Option.bind(
      TypDeferral.expand(~annotation=IdTagged.IdTag.temp(), f, a), ~f=abs =>
      beta(abs, arg)
    )
  | TypAbs(_)
  | TypParamAp(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | TypTuple(_)
  | Sum(_)
  | Prod(_)
  | Deferral
  | Label(_)
  | Rec(_)
  | Poly(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_)
  | TypeMember(_) =>
    TypDeferral.expand(~annotation=IdTagged.IdTag.temp(), fn, arg)
  };

/* Whether [ty] is a written `abs`, or one applied to arguments. */
let rec headed_by_abs = (ty: t): bool =>
  switch (written_term(ty)) {
  | TypAbs(_) => true
  | Parens(ty)
  | Projector(_, ty)
  | TypParamAp(ty, _) => headed_by_abs(ty)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | TypTuple(_)
  | Sum(_)
  | Prod(_)
  | Deferral
  | Label(_)
  | Rec(_)
  | Poly(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_)
  | TypeMember(_) => false
  };

let has_written_application: t => bool =
  somewhere(ty =>
    switch (written_term(ty)) {
    | TypParamAp(fn, _) => headed_by_abs(fn)
    /* No other form is an application. */
    | _ => false
    }
  );

/* Callee and arguments are reduced first and the result is not reduced
   again. That leaves no application of a written `abs` in a well-kinded
   type, as parameters have kind Type, so substituting for one applies
   nothing new; and it ends on an ill-kinded one, such as `abs x -> x(x)`
   applied to itself. */
let rec apply_written_abs = (ty: t): t =>
  has_written_application(ty) ? apply_written_abs_in(ty) : ty
and apply_written_abs_in = (ty: t): t =>
  map_term(
    ~f_typ=
      TypWalk.once((continue, ty) => {
        let (term, rewrap) = unwrap_written(ty);
        switch (term) {
        | TypParamAp(fn, arg) when headed_by_abs(fn) =>
          switch (
            TypDeferral.expand(
              ~annotation=Grammar.written(ty).annotation,
              fn,
              arg,
            )
          ) {
          /* `fn(String, _)` is `abs d -> fn(String, d)`, where nothing
             is deferred. */
          | Some(abs) => apply_written_abs(abs)
          | None =>
            let fn = apply_written_abs(fn);
            let arg = apply_written_abs(arg);
            beta(fn, arg)
            |> Option.value_map(
                 ~default=TypParamAp(fn, arg) |> rewrap,
                 ~f=also_called(names_of(ty)),
               );
          }
        /* An entry that takes no label shows none taken once reduced
           (map_entries, but with each part done once). */
        | Prod(entries) =>
          let done_ = continue(ty);
          switch (written_tuple(done_)) {
          | Entries(reduced) =>
            Prod(TupleEntry.close_types_as(entries, reduced)) |> rewrap
          /* Its parts are mapped, and it is what it was. */
          | MayBeTuple
          | NoTuple => done_
          };
        /* Terms as the user wrote them */
        | Unknown(Hole(MultiHole(_))) => ty
        | Unknown(
            Hole(EmptyHole | Invalid(_)) | SynSwitch | Erased(_) | Dynamic |
            Internal,
          )
        | Atom(_)
        | DrvQuoteTy(_)
        | Var(_)
        | List(_)
        | Arrow(_)
        | Sum(_)
        | Deferral
        | Label(_)
        | Parens(_)
        | Projector(_)
        | Rec(_)
        | Poly(_)
        | TypAbs(_)
        | TypParamAp(_)
        | TypTuple(_)
        | Path(_)
        | ProdProjection(_)
        | ProdExtension(_)
        | Sig(_)
        | TypeMember(_) => continue(ty)
        };
      }),
    ty,
  );

/* How many parts of a type are shown, and how many times longer than what is
   held of it a type may be written out before it is cut to that. */
let max_shown = 200;
let max_unfolding = 4;

/* A multi-argument list `TypTuple` is part of its enclosing `TypParamAp`,
   not a type of its own: cutting it to a single `…` changes the arity. */
let is_arg_bundle = (ty: t): bool =>
  switch (written_term(ty)) {
  | TypTuple(_) => true
  | Unknown(_)
  | TypeMember(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | Deferral
  | Sig(_)
  | Var(_)
  | Parens(_)
  | Projector(_)
  | List(_)
  | Path(_)
  | ProdProjection(_)
  | Rec(_)
  | Poly(_)
  | TypAbs(_)
  | TypParamAp(_)
  | ProdExtension(_)
  | Arrow(_)
  | Prod(_)
  | Sum(_) => false
  };

/* The types [ty] is made of, itself included, one object once, however often it
   is held, counted no further than [limit].

   What goes through a type below a growing call has to take each object once
   too. An argument that doubles at each step, `P((a, a))`, is one object more
   at each, and too much to walk through as a tree after a few. */
let size_up_to = (~parts=parts, limit: int, ty: t): int => {
  let count = ref(0);
  let seen = ObjectTable.create();
  let rec go = ty =>
    if (count^ < limit) {
      ObjectTable.find_or_add(
        seen,
        ty,
        () => {
          count := count^ + 1;
          List.iter(parts(ty), ~f=go);
        },
      );
    };
  go(ty);
  count^;
};

/* What [ty] is made of as it is shown. Parens and multi-argument bundles are
   neither a level nor a part, so that a type is cut the same with parens and
   without, and a multi-argument application keeps its arity. */
let rec shown_parts = (ty: t): list(t) =>
  List.concat_map(
    parts(ty),
    ~f=child => {
      let child = strip_wrappers(child);
      is_arg_bundle(child) ? shown_parts(child) : [child];
    },
  );

/* Whether [ty] has at most [limit] parts written out, at every place that holds
   one. Looks at no more than that many. */
let is_written_within = (limit: int, ty: t): bool => {
  let written = ref(0);
  let rec go = ty => {
    incr(written);
    written^ <= limit && List.for_all(shown_parts(ty), ~f=go);
  };
  go(strip_wrappers(ty));
};

/* How many levels of [ty] to show, if it is to be cut. */
let shown_levels = (ty: t): option(int) => {
  let ty = strip_wrappers(ty);
  let objects = () => size_up_to(~parts=shown_parts, Int.max_value, ty);
  if (is_written_within(max_shown, ty)
      || is_written_within(max_unfolding * objects(), ty)) {
    None;
  } else {
    /* Ends, as there are more than [max_shown] parts. */
    let rec levels = (n, written, level: list(t)) => {
      let written = written + List.length(level);
      written > max_shown
        ? n - 1
        : levels(n + 1, written, List.concat_map(level, ~f=shown_parts));
    };
    /* At least the form of the type itself. */
    Some(max(1, levels(0, 0, [ty])));
  };
};

let cut_mark = TyVar.of_written("…");

/* [ty] with [cut_mark] for what is made of parts below that many levels. */
let rec cut_below = (levels: int, ty: t): t => {
  let bare = strip_wrappers(ty);
  if (is_arg_bundle(bare)) {
    TypWalk.map_parts(cut_below(levels), ty);
  } else if (List.is_empty(parts(bare))) {
    ty;
  } else if (levels <= 0) {
    Var(cut_mark) |> temp;
  } else {
    let is_level = phys_equal(bare, ty);
    TypWalk.map_parts(cut_below(is_level ? levels - 1 : levels), ty);
  };
};

let fewest_levels = (tys: list(t)): option(int) =>
  List.filter_map(tys, ~f=shown_levels) |> List.min_elt(~compare=Int.compare);

/* Given [among], looks at those types once for all that it then cuts. */
let cut_outer = (~among: list(t)): (t => t) => {
  let fewest = lazy(fewest_levels(among));
  ty =>
    switch (shown_levels(ty)) {
    | None => ty
    | Some(levels) =>
      cut_below(
        Option.value_map(
          Lazy.force(fewest),
          ~default=levels,
          ~f=min(levels),
        ),
        ty,
      )
    };
};

/* Types nested inside non-type terms (Sig, MultiHole) are skipped by
   parts/cut_below; cut them too once the outer type itself is small. */
let cut_nested_terms = (ty: t): t =>
  TermBase.holds_other_terms(ty)
    ? map_term(
        ~f_typ=
          (continue, t) => {
            let t = phys_equal(t, ty) ? t : cut_outer(~among=[], t);
            TermBase.holds_other_terms(t) ? continue(t) : t;
          },
        ty,
      )
    : ty;

let cut_to_show = (~among: list(t)=[]): (t => t) => {
  let cut = cut_outer(~among);
  ty => cut_nested_terms(cut(ty));
};

/* A fold is how the editor shows a written type: a type shown in the
   inspector or a message is the one it hides (#2177). */
let as_displayed = (ty: t): t => ty |> forget_projectors |> apply_written_abs;

/* Put in the form they are displayed in first, as applying can put a variable
   under a binder that shadows it, and repeats nodes, each copy of which is to
   have ids of its own. */
let show_vars_in =
    (~ctx: Ctx.t=Ctx.empty, ~beside=no_names, tys: list(t))
    : (t => (t, Id.Map.t(shown_var))) => {
  let among = List.map(tys, ~f=as_displayed);
  let cut = cut_to_show(~among);
  let show = show_vars_in_displayed(~ctx, ~beside, List.map(among, ~f=cut));
  ty => show(cut(as_displayed(ty)));
};
