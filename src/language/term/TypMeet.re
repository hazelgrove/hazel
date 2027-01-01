/* Compare types and compute their meet, including recursive pairs. */

open Util;
open TypSyntax;
open TypSubstitution;
open TypBinding;
open TypHead;
open TypSignature;

/* Where in a type a function is: under the value members [members], at [ty]. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type fun_in = {
  members: list(Var.t),
  ty: t,
};

type comparison_error =
  | FunctionValue(fun_in)
  | HiddenPath(t)
  | AbstractMember(string);

/* Executing a comparison at ? still asks just about functions.
   Checking a written comparison also rules out hidden types. A
   manifest type is evidence used by module equality, but a function
   in that definition alone need never be compared as a value. */
let find_comparison_error =
    (~asked, ctx: Ctx.t, ty: t): option(comparison_error) => {
  let s = Definition.scope(ctx);
  Definition.obstacle(s, asked, Definition.of_typ(s, ty))
  |> Option.map(~f=((members, found: Definition.obstacle)) =>
       switch (found) {
       /* By what it is, as where a name is unfolded. */
       | A_function(v) =>
         FunctionValue({
           members,
           ty: IdTagged.with_called([], typ_of(s, v)),
         })
       | A_hidden(v) => HiddenPath(typ_of(s, v))
       | An_abstract(name) => AbstractMember(name)
       }
     );
};
let comparison_error = find_comparison_error(~asked=`Equality);

let fun_in = (ctx, ty) =>
  switch (find_comparison_error(~asked=`Functions, ctx, ty)) {
  | Some(FunctionValue(found)) => Some(found)
  | _ => None
  };

let has_fun_up_to_aliases = (ctx: Ctx.t, ty: t): bool =>
  Option.is_some(fun_in(ctx, ty));

let has_fun = has_fun_up_to_aliases(Ctx.empty_post_elaboration);

let written_unknown = (ty: t): bool =>
  switch (written_term(ty)) {
  | Unknown(_) => true
  | _ => false
  };

/* Whether [ty] is its own [head] whatever the ctx. */
let is_own_head = (ty: t): bool =>
  switch (written_term(ty)) {
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Label(_)
  | Poly(_)
  | TypAbs(_) => true
  | Deferral
  | Var(_)
  | Prod(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypeMember(_)
  | Sig(_) => false
  };

/* For [meet_of]. Two orders of three parameters take 1 of these, of four 6, and of
   five 266. */
let max_orders = 50;

/* A pair whose meet is being made: its question, the names in it, a self by its
   signature, and how many of these were bound on the way to it. What came back to it
   calls it [name]. */
type making = {
  question: string,
  names: list(Definition.needed),
  bound: list(TyVar.t),
  /* What the two are uses of, whatever the arguments. */
  definitions: option(string),
  name: TyVar.t,
  mutable came_back: bool,
};

let member_application = ty => {
  let (head, _) = head_and_args(ty);
  switch (written_term(head)) {
  | TypeMember(_) => true
  | Path(Select(_, TypeStep, _)) => Option.is_some(dependency(head))
  | _ => false
  };
};

/* [ty], an item of a signature, with [f] of each type in it that speaks of this
   signature or of one further out, and of none inside [ty] and no name bound there:
   `ζ.T`, `f(ζ.a).T` and `ζ.F(Int)`. [f] is given it as it is read outside [ty]. */
let map_owned = (~f: t => t): (t => t) => {
  /* Of the signatures inside, [up]. */
  let is_from_outside = (~up, ty) => {
    let is = ref(true);
    let look =
      map_refs_out(
        ~after=(_, ty) => ty,
        ~f=
          (~out, _, ty) => {
            if (out < up) {
              is := false;
            };
            ty;
          },
      );
    ignore(look(ty): t);
    is^;
  };
  let rec go = (~visits_at, ~bound, ~up, ty) =>
    if (TypWalk.member_depth(ty) <= up) {
      ty;
    } else {
      TypWalk.visit(visits_at(up), ty, () =>
        within(~visits_at, ~bound, ~up, ty)
      );
    }
  and within = (~visits_at, ~bound, ~up, ty) => {
    let under = tp => {
      let names = TPat.tyvars_of(tp);
      let visits_at =
        visits_by_depth_from(up => TypWalk.under(names, visits_at(up)));
      go(~visits_at, ~bound=names @ bound, ~up);
    };
    let is_owned =
      member_application(ty)
      && Option.is_some(dependency(fst(head_and_args(ty))))
      && is_from_outside(~up, ty)
      && !List.exists(free_vars(ty), ~f=List.mem(bound, ~equal=TyVar.equal));
    let (term, rewrap) = unwrap_written(ty);
    switch (term) {
    | _ when is_owned => further_in(~by=up, f(further_in(~by=- up, ty)))
    | Rec(tp, body) => Rec(tp, under(tp, body)) |> rewrap
    | Poly(tp, body) => Poly(tp, under(tp, body)) |> rewrap
    | TypAbs(tp, body) => TypAbs(tp, under(tp, body)) |> rewrap
    | Sig(Closed(_)) =>
      TypWalk.map_parts(go(~visits_at, ~bound, ~up=up + 1), ty)
    /* Nothing else binds a name or has a self. */
    | _ => TypWalk.map_parts(go(~visits_at, ~bound, ~up), ty)
    };
  };
  let visits_at = visits_by_depth();
  go(~visits_at, ~bound=[], ~up=0);
};

let has_synswitch =
  somewhere(ty =>
    switch (written_term(ty)) {
    | Unknown(SynSwitch) => true
    /* Any other form is what it says. */
    | _ => false
    }
  );

/* What two things that agree are joined to ([Thing.union]), and None for others. */
type hidden = Grammar.hidden(IdTagged.IdTag.t);
type joining = {
  /* Where they come from, if they are of the branches of one. */
  branching: option(Id.t),
  union: (hidden, hidden) => option(hidden),
};

let has_a_gap = (~of_other=?, path) =>
  List.exists(TypWalk.hidden_in(path), ~f=(it: hidden) =>
    Thing.has_a_gap(~of_other?, it.thing)
  );
let is_some_hidden = path =>
  switch (written_term(path)) {
  | Path(Hidden({ thing, _ })) => Thing.equal(thing, Some_hidden)
  | _ => false
  };
/* `[·]` for the thing at [path], with the type that it has there, of which [ended] is
   what is left. */
let some_hidden = (~ended=Fn.id, ctx, path): t => {
  let typ =
    TypNormal.path_value_type(ctx, path)
    |> Option.value_map(~default=temp(Unknown(Internal)), ~f=ended);
  temp(
    Path(
      Hidden({
        name: Thing.name(Some_hidden),
        thing: Some_hidden,
        typ,
        known: Known.nothing,
      }),
    ),
  );
};

/* RULE (the page, §6, branches). Two paths that are joined, step by step from
   their first names: `h, k` to z, `P, Q to R ⟹ P.m, Q.m to R.m`, and calls
   likewise. What is the same in both stays. `[·]` is joined to any other. Two that
   are one by a gap only, but for two vectors, as `F([h|·])` and `[h|·]`, are joined
   to `[·]`: so with these it can matter which two of three are joined first. */
let join_paths = (~part, ~joining, ctx, p, q) => {
  exception No_union;
  let has_a_gap = has_a_gap(~of_other=?joining.branching);
  let by_a_gap = has_a_gap(p) || has_a_gap(q);
  let the_same = p => by_a_gap ? raise(No_union) : p;
  let visits = TypWalk.visits();
  let rec go = (p: t, q: t): t =>
    TypWalk.visit_pair(
      visits,
      p,
      q,
      () => {
        let made = (step): t => temp(Path(step));
        switch (written_term(p), written_term(q)) {
        | _ when phys_equal(p, q) => p
        | (Path(Hidden(h)), Path(Hidden(k))) =>
          switch (joining.union(h, k)) {
          | Some(z) => phys_equal(z, h) ? p : made(Hidden(z))
          | None => the_same(p)
          }
        | (Path(Select(p, kind, name)), Path(Select(q, _, other)))
            when !by_a_gap || Label.equal(name, other) =>
          made(Select(go(p, q), kind, name))
        | (Prod(xs), Prod(ys)) =>
          switch (
            List.map2(xs, ys, ~f=(x, y) =>
              TupleEntry.map(a => go(a, TupleEntry.value(y)), x)
            )
          ) {
          | Ok(entries) => temp(Prod(entries))
          /* Of types with one value, whatever they are made of. */
          | Unequal_lengths => the_same(p)
          }
        | (Path(Call(f, x)), Path(Call(g, y))) =>
          let f = go(f, g);
          made(Call(f, go(x, y)));
        | (Path(Instantiate(p, a)), Path(Instantiate(q, b))) =>
          let p = go(p, q);
          made(Instantiate(p, part(a, b)));
        /* The same root, as they are joined. */
        | _ => fast_equal(p, q) ? p : the_same(p)
        };
      },
    );
  let first = (path: t): t =>
    switch (written_term(path)) {
    | Path(Select(owner, TypeStep, name)) =>
      with_term(
        path,
        Path(Select(canonical_path(ctx, owner), TypeStep, name)),
      )
    | _ => canonical_path(ctx, path)
    };
  let speaks_of_a_thing = path => !List.is_empty(TypWalk.hidden_in(path));
  let is_any = path =>
    is_some_hidden(path)
    || (
      switch (written_term(path)) {
      | Path(Select(owner, TypeStep, _)) => is_some_hidden(owner)
      | _ => false
      }
    );
  if (is_any(p)) {
    q;
  } else if (is_any(q)) {
    p;
  } else if (by_a_gap || speaks_of_a_thing(p) && speaks_of_a_thing(q)) {
    let (p, q) = (first(p), first(q));
    try(go(p, q)) {
    | No_union =>
      switch (written_term(p)) {
      | Path(Select(owner, TypeStep, name)) =>
        temp(Path(Select(some_hidden(ctx, owner), TypeStep, name)))
      | _ => some_hidden(ctx, p)
      }
    };
  } else {
    p;
  };
};

/* A module may become visible only when a type argument is supplied.
   Its declared members then need the same guard at an unknown as
   they would have received during elaboration. */
let needs_payload_guard = (written, stored) =>
  has_hole_item(written) || has_unknown(written) && has_hole_item(stored);

type meet_purpose =
  | Common
  | Refine_member
  | Guard_payload;

/* RULE. `σ ⊓ τ`, for types that are consistent, stands for the trees that both
   stand for. It is the one that says more, if one does, by the names it has.
   Otherwise it is made of the meets of the parts: of the arguments, if both are
   uses of one definition, or else of what is below the two heads. A question
   that comes back is a new recursive type, named where it was asked first.

   Two consistent types lead to finitely many questions (Compare.run), and this
   asks the same ones, so it would end. But a question that comes back is one type
   only for what is below where it was asked first, so it is made again beside that,
   and a definition that calls itself with its parameters in other orders leads to
   more types than there is room for. So None after [max_orders] uses of two
   definitions inside a use of the same two at other arguments.

   With [Refine_member], [a] is a definition in a signature and [b] what a module
   has for it: each `?` of the first is filled from the second, and a type that
   the signature hides stays hidden.

   `τ ⊓ ?` is τ, whatever τ speaks of: so what a branch hides stays hidden beside a `?`
   of another. [beside_a_hole]: what is left of τ there, for who asks something else. */
let meet_of =
    (
      ~on_misfit=?,
      ~labels_known,
      ~purpose,
      ~joining,
      ~beside_a_hole: t => t=Fn.id,
      ctx: Ctx.t,
      a: t,
      b: t,
    )
    : option(t) => {
  exception Too_many_orders;
  let orders = ref(0);
  /* The meets that speak of none that was being made around them, by their questions,
     each with the two types. Two that are written alike, by the same names, have the
     same one wherever they are. */
  let made_before = Hashtbl.create((module String));
  let is = (judgment, ctx, a, b) =>
    switch (
      Compare.types(
        ~on_misfit?,
        ~casts=labels_known,
        ~branching=?joining.branching,
        judgment,
        ctx,
        a,
        b,
      )
    ) {
    | Yes(_) => true
    | No
    | Stopped => false
    };
  let rec without_parens = ty =>
    switch (written_term(ty)) {
    | Parens(ty)
    | Projector(_, ty) => without_parens(ty)
    | _ => ty
    };
  /* A name for a hole must not displace an explicit answer. */
  let with_unknown = (ctx, p, answer, other) =>
    switch (p) {
    | Grammar.Dynamic
        when !is_own_head(other) && written_unknown(head(ctx, other)) => answer
    | _ => beside_a_hole(other)
    };
  let name: Definition.needed => option(TyVar.t) =
    fun
    | A_name(x) => Some(x)
    /* A self is no type: what is said of it is a parameter ([at_parameters]). */
    | An_unknown(_)
    | Of_nobody => None;
  let is_bound_in = (bound, what) =>
    Option.exists(name(what), ~f=List.mem(bound, ~equal=TyVar.equal));
  /* What was made for [it], a function of the names bound around that, at these. */
  let at_names = (fn, it, names) =>
    switch (
      List.filter_map(List.zip_exn(it.names, names), ~f=((x, y)) =>
        is_bound_in(it.bound, x) ? name(y) : None
      )
    ) {
    | [] => fn
    | [_, ..._] as names =>
      let args = List.map(names, ~f=x => Var(x) |> temp);
      TypParamAp(fn, argument_group(args)) |> temp;
    };
  /* [depth]: how many signatures of the two types are around. */
  let rec meet = (~making: list(making), ~bound, ~depth: int, ctx, a, b): t => {
    /* What says all of the other is their meet, but for what is left of it beside a hole
       of the other. */
    let says_all = (a, b) =>
      switch (Compare.types(~casts=labels_known, Keeps_meet, ctx, a, b)) {
      | Yes(by_a_hole) =>
        phys_equal(beside_a_hole(a), a) || !Lazy.force(by_a_hole)
      | No
      | Stopped => false
      };
    let (a, b) = (without_parens(a), without_parens(b));
    switch (purpose, written_term(a), written_term(b)) {
    | (_, Unknown(p1), Unknown(p2)) =>
      let ty = Unknown(meet_type_provenance(p1, p2)) |> temp;
      equal(ty, a) ? a : equal(ty, b) ? b : ty;
    | (_, Unknown(p), _) => with_unknown(ctx, p, a, b)
    | (_, _, Unknown(p)) => with_unknown(ctx, p, b, a)
    /* A checked payload only needs a new meet where the requested
       signature or the stored module still has a hole. */
    | (Guard_payload, _, _) =>
      needs_payload_guard(a, b)
        ? by_parts(~making, ~bound, ~depth, ctx, a, b) : b
    | (Refine_member, _, _) =>
      member_application(a) || !has_unknown(a)
        ? a : by_parts(~making, ~bound, ~depth, ctx, a, b)
    | (Common, _, _) when says_all(a, b) =>
      /* What an expression still has to synthesize is not forgotten. */
      has_synswitch(b) && !has_synswitch(a) && says_all(b, a) ? b : a
    | (Common, _, _) when says_all(b, a) => b
    | (Common, _, _) =>
      switch (by_arguments(~making, ~bound, ~depth, ctx, a, b)) {
      | Some(ty) => ty
      | None => by_parts(~making, ~bound, ~depth, ctx, a, b)
      }
    };
  }
  /* Only a definition can come back to itself. */
  and by_parts = (~making, ~bound, ~depth, ctx, a, b) =>
    (is_own_head(a) && is_own_head(b) ? by_heads : by_question)(
      ~making,
      ~bound,
      ~depth,
      ctx,
      a,
      b,
    )
  /* `D(σ̄) ⊓ D(τ̄)` is `D(σ̄ ⊓ τ̄)`, unless an argument that goes into a path is
     not the same. */
  and by_arguments = (~making, ~bound, ~depth, ~through=true, ctx, a, b) =>
    switch (written_term(a), written_term(b)) {
    | (TypParamAp(f, xs), TypParamAp(g, ys)) when is(Equal, ctx, f, g) =>
      let s = Definition.scope(~casts=labels_known, ctx);
      let uses =
        Definition.uses_of_parameters(
          s,
          ~params=0,
          ~entry=[],
          Definition.of_typ(s, f),
        );
      let argument = (i, (x, y)) =>
        switch (List.nth(uses, i)) {
        | Some(Compatible) =>
          is(Consistent, ctx, x, y)
            ? Some(meet(~making, ~bound, ~depth, ctx, x, y)) : None
        | Some(Exact) => is(Equal, ctx, x, y) ? Some(x) : None
        | Some(Idle)
        | None => Some(x)
        };
      switch (List.zip(TypDeferral.slots(xs), TypDeferral.slots(ys))) {
      | Ok(pairs) =>
        Option.all(List.mapi(pairs, ~f=argument))
        |> Option.map(~f=args => at_args(f, [argument_group(args)]))
      | Unequal_lengths => None
      };
    /* Compare can see one family through projections and aliases.
       Take its arguments there too, before unfolding a growing call. */
    | _ when through && !is_own_head(a) && !is_own_head(b) =>
      by_arguments(
        ~making,
        ~bound,
        ~depth,
        ~through=false,
        ctx,
        last_call(ctx, a),
        last_call(ctx, b),
      )
    /* No common application. The heads have to meet by parts. */
    | _ => None
    }
  /* The two definitions of which these are uses, without the arguments, and None if
     there are none. */
  and definitions = (ctx, a, b) => {
    let rec without_arguments = (~labels=[], ~applied=false, ty) =>
      switch (written_term(ty)) {
      | TypParamAp(f, _) => without_arguments(~labels, ~applied=true, f)
      | ProdProjection(ty, label) =>
        without_arguments(
          ~labels=[
            Option.value(Label.name(label), ~default="?"),
            ...labels,
          ],
          ~applied,
          ty,
        )
      | Parens(ty)
      | Projector(_, ty) => without_arguments(~labels, ~applied, ty)
      | _ => (ty, labels, applied)
      };
    let (f, labels1, applied1) = without_arguments(a);
    let (g, labels2, applied2) = without_arguments(b);
    applied1 || applied2
      ? Some(
          String.concat(
            ~sep="|",
            [
              fst(Compare.question(~casts=labels_known, ctx, f, g)),
              String.concat(~sep=".", labels1),
              String.concat(~sep=".", labels2),
            ],
          ),
        )
      : None;
  }
  and by_question = (~making, ~bound, ~depth, ctx, a, b) => {
    let (question, names) = Compare.question(~casts=labels_known, ctx, a, b);
    /* `Self_outside(n)` says how many signatures out from here a self is. One
       signature further in another self is called so. */
    let by_signature =
      List.map(
        names,
        ~f=
          fun
          | Definition.An_unknown(Self_outside(n)) =>
            Definition.An_unknown(Self_outside(n - depth))
          | (
              An_unknown(Around(_) | Self_around(_) | New(_)) | A_name(_) |
              Of_nobody
            ) as it => it,
      );
    /* The names that were bound around the first can be others now. */
    let comes_back = it =>
      String.equal(it.question, question)
      && List.for_all2_exn(it.names, by_signature, ~f=(x, y) =>
           is_bound_in(it.bound, x)
             ? Option.is_some(name(y)) : Definition.equal_needed(x, y)
         );
    let before =
      Hashtbl.find_multi(made_before, question)
      |> List.find_map(~f=((others, x, y, ty)) =>
           List.equal(Definition.equal_needed, others, names)
           && fast_equal_with_annotations(a, x)
           && fast_equal_with_annotations(b, y)
             ? Some(ty) : None
         );
    let keep = ty => {
      let is_free = ({ name, _ }: making) =>
        List.mem(free_vars(ty), name, ~equal=TyVar.equal);
      if (!List.exists(making, ~f=is_free)) {
        Hashtbl.add_multi(
          made_before,
          ~key=question,
          ~data=(names, a, b, ty),
        );
      };
      ty;
    };
    switch (List.find(making, ~f=comes_back), before) {
    | (Some(it), _) =>
      it.came_back = true;
      at_names(Var(it.name) |> temp, it, names);
    | (None, Some(ty)) => ty
    | (None, None) =>
      switch (at_parameters(ctx, a, b)) {
      | Some((params, args, a, b)) =>
        by_question(
          ~making,
          ~bound=List.concat_map(params, ~f=TPat.tyvars_of) @ bound,
          ~depth,
          List.fold(params, ~init=ctx, ~f=bind_apart),
          a,
          b,
        )
        |> subst_many(args, params)
        |> keep
      | None =>
        by_new_question(
          ~making,
          ~bound,
          ~depth,
          ctx,
          (question, names, by_signature),
          a,
          b,
        )
        |> keep
      }
    };
  }
  /* RULE. What a question says of a self is a parameter of it. A recursive type is one
     question at every depth, `D(ζ.T) ⊓ E(ζ.T)`, but each ζ is another module: so
     its meet is `X(ζ.T)`, for the `X(t)` that is `D(t) ⊓ E(t)`. None if it says
     nothing of one. */
  and at_parameters = (ctx, a, b) => {
    let found = ref([]);
    let parameter = ty =>
      switch (List.find(found^, ~f=((_, arg)) => is(Equal, ctx, arg, ty))) {
      | Some((x, _)) => Var(x) |> temp
      | None =>
        let taken = x =>
          is_bound(ctx, x)
          || List.exists(found^, ~f=((y, _)) => TyVar.equal(x, y));
        let x = TyVar.fresh(~taken, TyVar.of_written("t"));
        found := [(x, ty), ...found^];
        Var(x) |> temp;
      };
    let a = map_owned(~f=parameter, a);
    let b = map_owned(~f=parameter, b);
    switch (List.rev(found^)) {
    | [] => None
    | [_, ..._] as found =>
      let (names, args) = List.unzip(found);
      let params = List.map(names, ~f=x => (Var(x): TPat.term) |> TPat.temp);
      Some((params, args, a, b));
    };
  }
  and by_new_question =
      (~making, ~bound, ~depth, ctx, (question, names, by_signature), a, b) => {
    let definitions = definitions(ctx, a, b);
    if (Option.is_some(definitions)
        && List.exists(making, ~f=it =>
             Option.equal(String.equal, it.definitions, definitions)
           )) {
      incr(orders);
      if (orders^ > max_orders) {
        raise(Too_many_orders);
      };
    };
    let own_name =
      List.find_map([a, b], ~f=ty =>
        switch (written_term(fst(head_and_args(ty)))) {
        | Rec(tp, _) => TPat.tyvar_of_utpat(tp)
        /* It has another name, or none. */
        | _ => None
        }
      )
      |> Option.value(~default=TyVar.of_written("X"));
    let it = {
      question,
      names: by_signature,
      bound,
      definitions,
      name: TyVar.fresh(~taken=is_bound(ctx), own_name),
      came_back: false,
    };
    let tp: TPat.t = Var(it.name) |> TPat.temp;
    let ty =
      by_heads(
        ~making=[it, ...making],
        ~bound,
        ~depth,
        bind_apart(ctx, tp),
        a,
        b,
      );
    if (!it.came_back) {
      ty;
    } else {
      let params =
        List.filter(names, ~f=is_bound_in(bound))
        |> List.filter_map(~f=name)
        |> List.map(~f=x => (Var(x): TPat.term) |> TPat.temp);
      at_names(Rec(tp, type_function(params, ty)) |> temp, it, names);
    };
  }
  and by_heads = (~making, ~bound, ~depth, ctx, a, b) => {
    let (a, b) = (head(ctx, a), head(ctx, b));
    let part = meet(~making, ~bound, ~depth, ctx);
    let part_under = tp =>
      meet(
        ~making,
        ~bound=TPat.tyvars_of(tp) @ bound,
        ~depth,
        bind_apart(ctx, tp),
      );
    let made = (term: term) => temp(term);
    switch (written_term(a), written_term(b)) {
    | (Unknown(Dynamic), Unknown(_)) => a
    | (Unknown(p), _) => with_unknown(ctx, p, a, b)
    | (_, Unknown(p)) => with_unknown(ctx, p, b, a)
    | (List(x), List(y)) => made(List(part(x, y)))
    | (Arrow(x1, y1), Arrow(x2, y2)) =>
      made(Arrow(part(x1, x2), part(y1, y2)))
    | (Prod(xs), Prod(ys)) => entries(~part, a, xs, ys)
    | (Sum(xs), Sum(ys)) =>
      ConstructorMap.meet(equal, (x, y) => Some(part(x, y)), xs, ys)
      |> Option.value_map(~default=a, ~f=ctrs => made(Sum(ctrs)))
    | (Poly(tp1, x), Poly(tp2, y)) =>
      switch (shared_binders(ctx, tp1, x, tp2, y)) {
      | Some((tp, x, y)) => made(Poly(tp, part_under(tp, x, y)))
      | None => a
      }
    | (TypAbs(tp1, x), TypAbs(tp2, y)) =>
      switch (shared_binders(ctx, tp1, x, tp2, y)) {
      | Some((tp, x, y)) => made(TypAbs(tp, part_under(tp, x, y)))
      | None => a
      }
    | (TypParamAp(f, x), TypParamAp(g, y)) =>
      let fn = part(f, g);
      switch (written_term(fn)) {
      | Unknown(_) => fn
      | _ => made(TypParamAp(fn, part(x, y)))
      };
    | (TypTuple(xs), TypTuple(ys)) when List.length(xs) == List.length(ys) =>
      made(TypTuple(List.map2_exn(xs, ys, ~f=part)))
    /* `h.T, k.T` give `z.T`. */
    | (Path(_), Path(_)) =>
      switch (purpose) {
      | Common when is(Consistent, ctx, a, b) =>
        join_paths(~part, ~joining, ctx, a, b)
      | Common
      | Refine_member
      | Guard_payload => a
      }
    | (Sig(s), _)
        when
          Poly.equal(purpose, Guard_payload)
          && Sig.has_hole_item(Sig.items(s)) => a
    | (Sig(Closed(xs)), Sig(Closed(ys))) =>
      let part = meet(~making, ~bound, ~depth=depth + 1, ctx);
      items(~part, ~same=is(Equal, ctx), ctx, xs, ys);
    /* No other two heads have parts, or they are no two that are consistent. A
       definition with another form than the module's is refused by the seal. */
    | _ => a
    };
  }
  /* A label that one of the two has, and none if one says that there is none. */
  and entries = (~part, a, xs, ys) => {
    let (xs, ys) =
      TupleEntry.(without_repeated_labels(xs), without_repeated_labels(ys));
    let claims = List.map(~f=label_claim);
    switch (
      TupleEntry.line_up_all(
        ~on_misfit?,
        ~shared_holes=labels_known,
        claims(xs),
        claims(ys),
      )
    ) {
    | Misfit => a
    | Fit(slots)
    | MayFit(slots) =>
      let entry = (slot, x, y) =>
        TupleEntry.(with_slot(slot, part(value(x), value(y))))
        |> closed_if(is_closed(x) || is_closed(y));
      Prod(List.map3_exn(slots, xs, ys, ~f=entry)) |> temp;
    };
  }
  /* The items of the first, then the members that only the second has, then a hole
     for the kinds of members that both still allow. Each is read on its own, with
     a sibling's definition for the sibling, so the order of the items does not
     tell. */
  and items = (~part, ~same, ctx, xs, ys) => {
    let read1 = resolved_items(~ctx, Closed(xs));
    let read2 = resolved_items(~ctx, Closed(ys));
    let (members1, members2) = (Sig.members(read1), Sig.members(read2));
    let only2 =
      List.filter(members2, ~f=m => !Sig.contains(members1, m))
      |> List.map(~f=Sig.item_of_member);
    let shared_hole = (x, y) =>
      switch (Sig.typ_of_item(x), Sig.typ_of_item(y)) {
      | (Some(t), Some(u)) when !same(t, u) =>
        let ty = part(t, u);
        Sig.map_typ(_ => ty, x);
      | _ => x
      };
    let holes =
      if (labels_known) {
        switch (
          List.map2(item_holes(read1), item_holes(read2), ~f=shared_hole)
        ) {
        | Ok(holes) => holes
        | Unequal_lengths => []
        };
      } else {
        Sig.common_holes(
          Sig.holes(ClosedSig.items(xs)),
          Sig.holes(ClosedSig.items(ys)),
        );
      };
    /* An item stays as written while those before it do: what it says of them is
       then the same. */
    let (_, items) =
      List.fold_map(
        List.zip_exn(ClosedSig.items(xs), read1),
        ~init=true,
        ~f=(as_before, (written, item)) =>
        switch (corresponding(members2, item)) {
        | Some((ty, Some(other))) =>
          let met = part(ty, other);
          let as_before = as_before && phys_equal(met, ty);
          (
            as_before,
            Some(as_before ? written : Sig.map_typ(_ => met, item)),
          );
        | Some((_, None)) => (as_before, Some(as_before ? written : item))
        | None => (
            as_before,
            Option.some_if(
              Option.is_some(Sig.member_of_item(item)),
              written,
            ),
          )
        }
      );
    Sig(Closed(ClosedSig.of_items(List.filter_opt(items) @ only2 @ holes)))
    |> temp;
  };
  switch (meet(~making=[], ~bound=[], ~depth=0, ctx, a, b)) {
  | ty => Some(ty)
  | exception Too_many_orders => None
  };
};

/* A normalized extension retaining a label hole can still change arity
   when the label is filled. A cast or equality cannot rely on the static
   unknown head in its place, even inside a constructor with no payload. */
let pending_extension =
  somewhere(ty =>
    switch (written_term(ty)) {
    | ProdExtension(_) => has_label_hole(ty)
    | _ => false
    }
  );

/* Whether two types are consistent, and their meet if they are. One without the
   other is of no use, so where the meet is stopped the answer is too. */
let rec compare_and_meet =
        (
          ~on_misfit=?,
          ~labels_known=false,
          ~joining=?,
          ~beside_a_hole=?,
          ctx: Ctx.t,
          a: t,
          b: t,
        ) => {
  let joining =
    switch (joining) {
    | Some(joining) => joining
    | None => joining_of(ctx)
    };
  if (labels_known
      && !written_unknown(a)
      && !written_unknown(b)
      && (pending_extension(a) || pending_extension(b))) {
    (Compare.Stopped, None);
  } else {
    switch (
      Compare.types(
        ~on_misfit?,
        ~casts=labels_known,
        ~branching=?joining.branching,
        Consistent,
        ctx,
        a,
        b,
      )
    ) {
    | Yes(_) as yes =>
      switch (
        meet_of(
          ~on_misfit?,
          ~labels_known,
          ~purpose=Common,
          ~joining,
          ~beside_a_hole?,
          ctx,
          a,
          b,
        )
      ) {
      | Some(_) as met => (yes, met)
      | None => (Compare.Stopped, None)
      }
    | (No | Stopped) as answer => (answer, None)
    };
  };
}
/* RULE (the page, §6, branches). The entry of a vector has the join of the two.
   The same two give one object. */
and joining_of =
    (~branching=?, ~known=(~joining as _, _, _, _, _) => Known.nothing, ctx) => {
  let made = Hashtbl.Poly.create();
  let rec joining = {
    branching,
    union: (h, k) => union(h, k),
  }
  and union = (h: hidden, k: hidden) =>
    switch (Thing.union(h.thing, k.thing)) {
    | None => None
    | Some(z) when Thing.equal(z, h.thing) => Some(h)
    | Some(z) when Thing.equal(z, k.thing) => Some(k)
    | Some(thing) =>
      Hashtbl.find_or_add(
        made,
        (h.name, k.name),
        ~default=() => {
          let typ =
            snd(compare_and_meet(~joining, ctx, h.typ, k.typ))
            |> Option.value(~default=h.typ);
          (
            {
              name: Thing.name(thing),
              thing,
              typ,
              known: known(~joining, ctx, typ, h.known, k.known),
            }: hidden
          );
        },
      )
      |> Option.some
    };
  joining;
};
let joining = joining_of;
let compare = (~labels_known=?, ctx, a, b) =>
  fst(compare_and_meet(~labels_known?, ctx, a, b));
let meet = (~labels_known=?, ~joining=?, ~beside_a_hole=?, ctx, a, b) =>
  snd(
    compare_and_meet(~labels_known?, ~joining?, ~beside_a_hole?, ctx, a, b),
  );

/* [checked] is such a meet, with `?` for what the signature hides. Where there are
   too many orders, the holes of [declared] stay. */
let refine_member = (ctx, declared, checked) =>
  meet_of(
    ~labels_known=true,
    ~purpose=Refine_member,
    ~joining=joining(ctx),
    ctx,
    declared,
    checked,
  )
  |> Option.value(~default=declared);

let guarded_payload = (ctx, written, stored) =>
  needs_payload_guard(written, stored)
    ? meet_of(
        ~labels_known=true,
        ~purpose=Guard_payload,
        ~joining=joining(ctx),
        ~beside_a_hole=
          ty => has_hole_item(ty) && is_module(ctx, ty) ? any_module : ty,
        ctx,
        written,
        stored,
      )
    : Some(stored);

/* Two types that are written alike need no reduction. */
let equal_up_to_aliases = (ctx: Ctx.t, a: t, b: t): bool =>
  fast_equal(a, b)
  || (
    switch (Compare.types(Equal, ctx, a, b)) {
    | Yes(_) => true
    | No
    | Stopped => false
    }
  );

let synswitch_to_internal = (ty: t): t =>
  has_synswitch(ty)
    ? map_term(
        ~f_typ=
          TypWalk.once((continue, ty: t) =>
            switch (written_term(ty)) {
            | Unknown(SynSwitch) => with_term(ty, Unknown(Internal))
            /* Every other type is kept, with the same done inside it: also
               right for a type former added later. */
            | _ => continue(ty)
            }
          ),
        ty,
      )
    : ty;

/* Whether [match_synswitch] can fill anything in [ty]: a synswitch, or what a
   tuple's entry leaves open of its label. */
let is_to_fill =
  somewhere(ty =>
    switch (written_term(ty)) {
    | Unknown(SynSwitch) => true
    | Prod(entries) => List.exists(entries, ~f=is_open_entry)
    /* Any other form is what it says. */
    | _ => false
    }
  );
/* [filled]: what each object was found to become with another beside it, so that
   each pair is matched once. */
let rec match_with =
        (~ctx, ~filled: TypWalk.visits(list((t, t))), t1: t, t2: t): t =>
  if (!is_to_fill(t1)) {
    t1;
  } else {
    TypWalk.visit_pair(filled, t1, t2, () =>
      match_within(~ctx, ~filled, t1, t2)
    );
  }
and match_within = (~ctx, ~filled, t1, t2) => {
  let match_synswitch = match_with(~ctx, ~filled);
  /* Expose only the structure needed to match a pattern. A synthesis
     request takes the original type, including its name. */
  let t2 =
    switch (ctx) {
    | Some(ctx) when !is_syn(t1) && !is_own_head(t2) => head(ctx, t2)
    | Some(_)
    | None => t2
    };
  let (term1, rewrap1) = unwrap_written(t1);
  switch (term1, written_term(t2)) {
  | (Parens(t1), _) => Parens(match_synswitch(t1, t2)) |> rewrap1
  | (Projector(data, t1), _) =>
    Projector(data, match_synswitch(t1, t2)) |> rewrap1
  | (Unknown(SynSwitch), _) => t2
  // These cases can't have a synswitch inside
  | (Unknown(_), _)
  | (Atom(_), _)
  | (DrvQuoteTy(_), _)
  | (Label(_), _)
  | (Deferral, _)
  | (Var(_), _)
  | (Rec(_), _)
  | (TypeMember(_), _)
  | (TypAbs(_), _)
  | (Path(_), _)
  | (ProdProjection(_), _)
  | (ProdExtension(_), _) => t1
  // These might
  | (List(ty1), List(ty2)) => List(match_synswitch(ty1, ty2)) |> rewrap1
  | (List(_), _) => t1
  | (TypParamAp(t1a, t1b), TypParamAp(t2a, t2b)) =>
    TypParamAp(match_synswitch(t1a, t2a), match_synswitch(t1b, t2b))
    |> rewrap1
  /* A type of another form has no matching parts to fill an application's
     synswitches from. */
  | (TypParamAp(_), _) => t1
  | (TypTuple(ts1), TypTuple(ts2)) when List.length(ts1) == List.length(ts2) =>
    TypTuple(List.map2_exn(ts1, ts2, ~f=match_synswitch)) |> rewrap1
  /* Without a tuple of the same width there are no matching parts to fill
     synswitches from. */
  | (TypTuple(_), _) => t1
  | (Arrow(ty1, ty2), Arrow(ty1', ty2')) =>
    Arrow(match_synswitch(ty1, ty1'), match_synswitch(ty2, ty2')) |> rewrap1
  | (Arrow(_), _) => t1
  | (Prod(tys1), Prod(tys2)) when List.length(tys1) == List.length(tys2) =>
    /* an unknown label takes t2's */
    let match_entry = (e1: TupleEntry.t(t), e2: TupleEntry.t(t)) =>
      switch (e1, e2) {
      | (
          Labeled(
            eq,
            { term: EmptyHole | Invalid(_) | MultiHole(_), _ },
            ty1,
          ),
          Labeled(_, l2, ty2),
        ) =>
        Grammar.Labeled(eq, l2, match_synswitch(ty1, ty2))
      | (
          Labeled(eq, { term: Label(_) | ExplicitNonlabel, _ } as l1, ty1),
          Labeled(_, _, ty2),
        ) =>
        Labeled(eq, l1, match_synswitch(ty1, ty2))
      | (Unlabeled(ty1), Unlabeled(ty2)) =>
        closed_if(
          is_closed(e1) || is_closed(e2),
          Unlabeled(match_synswitch(ty1, ty2)),
        )
      /* A label hole can also stand for no label. */
      | (
          Labeled(
            eq,
            {
              term: ExplicitNonlabel | Invalid(_) | EmptyHole | MultiHole(_),
              _,
            } as l1,
            ty1,
          ),
          Unlabeled(ty2),
        ) =>
        Labeled(eq, l1, match_synswitch(ty1, ty2))
      | (Unlabeled(ty1), Labeled(_, { term: ExplicitNonlabel, _ }, ty2)) =>
        closed_if(true, Unlabeled(match_synswitch(ty1, ty2)))
      | (
          Unlabeled(ty1),
          Labeled(
            eq,
            { term: Label(_) | Invalid(_) | EmptyHole | MultiHole(_), _ } as l2,
            ty2,
          ),
        ) =>
        switch (entry_unknown(ty1)) {
        | Some(SynSwitch) => Labeled(eq, l2, match_synswitch(ty1, ty2))
        | Some(Dynamic | Internal | Erased(_) | Hole(_)) => e1
        /* Only a label hole lines up with it, and stands for no label. */
        | None => Unlabeled(match_synswitch(ty1, ty2))
        }
      | (Labeled(_, { term: Label(_), _ }, _), Unlabeled(_)) => e1
      };
    let aligned =
      TupleEntry.arrange(~place=label_claim, ~entry=label_claim, tys1, tys2);
    Prod(
      List.map2_exn(tys1, aligned, ~f=(e1, e2) =>
        may_line_up(e1, e2) ? match_entry(e1, e2) : e1
      ),
    )
    |> rewrap1;
  | (Prod(_), _) => t1
  | (Sum(sm1), Sum(sm2)) =>
    let sm' =
      ConstructorMap.match_synswitch(match_synswitch, equal, sm1, sm2);
    Sum(sm') |> rewrap1;
  | (Sum(_), _) => t1
  /* A written poly can leave a tuple label open. Only a synthetic
     body asks for the whole poly, including its binder. */
  | (Poly(_, body), Poly(_)) => is_syn(body) ? t2 : t1
  | (Sig(_), Poly(_))
  | (
      Poly(_) | Sig(_),
      Unknown(_) | Atom(_) | DrvQuoteTy(_) | Deferral | Label(_) | Var(_) |
      Rec(_) |
      TypAbs(_) |
      Path(_) |
      ProdProjection(_) |
      ProdExtension(_) |
      List(_) |
      TypParamAp(_) |
      TypTuple(_) |
      Arrow(_) |
      Prod(_) |
      Sum(_) |
      TypeMember(_) |
      Sig(_) |
      Parens(_) |
      Projector(_),
    ) => t1
  };
};
let match_synswitch = (~ctx=?, t1: t, t2: t): t =>
  match_with(~ctx, ~filled=TypWalk.visits(), t1, t2);

let all_consistent_with = (~on_misfit=?, ctx: Ctx.t, tys: list(t)): bool =>
  List.fold(tys, ~init=Some(temp(Unknown(Internal))), ~f=(met, ty) =>
    Option.bind(met, ~f=acc =>
      snd(compare_and_meet(~on_misfit?, ctx, ty, acc))
    )
  )
  |> Option.is_some;

let all_consistent = (ctx, tys) => all_consistent_with(ctx, tys);

let is_meet_stopped = (ctx: Ctx.t, tys: list(t)): bool =>
  List.fold_until(
    tys,
    ~init=temp(Unknown(Internal)),
    ~finish=_ => false,
    ~f=
      (met, ty) =>
        switch (compare_and_meet(ctx, ty, met)) {
        | (_, Some(met)) => Continue(met)
        | (Stopped, None) => Stop(true)
        | (Yes(_) | No, None) => Stop(false)
        },
  );

let is_consistent = (ctx: Ctx.t, ty1: t, ty2: t): bool =>
  switch (compare(ctx, ty1, ty2)) {
  | Yes(_) => true
  | No
  | Stopped => false
  };

let is_more_precise = (ctx: Ctx.t, ty1: t, ty2: t): bool =>
  switch (Compare.types(More_precise, ctx, ty1, ty2)) {
  | Yes(_) => true
  | No
  | Stopped => false
  };

/* Prefer the call to the declaring family. An alias S(x) = T(Int) can
   equal T as a type function when T ignores its argument, but the call
   in S(Bool) still supplies Int. If the constructor was bound again by
   U = T, neither call names U. Look from the sum back out so the call
   that supplies its arguments wins over an equivalent alias. */
let called_by_family = (ctx, ~owner, ty): option(list(t)) => {
  let calls = calls(ctx, ty);
  let find = (calls, matches) =>
    List.find_map(
      calls,
      ~f=call => {
        let (fn, args) = head_and_args(call);
        Option.some_if(matches(fn, owner), args);
      },
    );
  switch (find(calls, equal)) {
  | Some(_) as args => args
  | None => find(List.rev(calls), equal_up_to_aliases(ctx))
  };
};
let unfold_sum = (ctx, ty) => {
  let head_of = head_by_path(ctx);
  let head = head_of(ty);
  switch (written_term(head)) {
  | Unknown(Hole(MultiHole([Typ(held)]))) => head_of(held)
  /* Only unknown_with_constructors holds another type. */
  | _ => head
  };
};

/* The first family on the way to the head of [ty] that [f] finds something of,
   before its arguments are put in. */
let find_family = (ctx, ty, ~f) => {
  let in_calls = ty =>
    List.find_map(calls(ctx, ty), ~f=call => f(fst(head_and_args(call))));
  switch (in_calls(ty), written_term(head(ctx, ty))) {
  | (None, Unknown(Hole(MultiHole([Typ(held)])))) => in_calls(held)
  | (found, _) => found
  };
};

/* The constructors of the sum [ty] denotes. A recursive type is unrolled,
   and a higher-kinded recursive family at an argument unfolded, so that
   the constructor types do not mention the rec parameter; their payloads
   refer back to the family at their own (possibly different, for
   non-uniform recursion) arguments. The unrolling need not be a sum
   itself: `type T = Either(T(Int), _)` unfolds at `Bool` to
   `Either(T(Int), Bool)`, a sum once reduced. A loop
   (`type T(a) = Id(T(a))`) has no constructors. The `?` in place of an
   ill-kinded type has those of the type function it holds, so that
   `Done(3)` at `M.Res(Int)`, which lacks an argument, is no unknown name:
   `M`'s constructors are found by the expected type alone. A disputed
   type member holds its constructors in the same way. Only once, as
   `type T(a) = T(a, a)` holds itself. */
let get_sum_constructors = (ctx: Ctx.t, ty: t): option(sum_map) =>
  switch (written_term(unfold_sum(ctx, ty))) {
  | Sum(sm) => Some(sm)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | Prod(_)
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
  | TypeMember(_) => None
  };

/* Exactly a synthetic unknown, with no look-through (cf. is_syn). */
let is_syn_switch = (ty: t): bool =>
  switch (ty |> written_term) {
  | Unknown(SynSwitch) => true
  | Unknown(Hole(_) | Dynamic | Internal | Erased(_))
  | Parens(_)
  | Projector(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Deferral
  | Label(_)
  | Var(_)
  | Rec(_)
  | Poly(_)
  | List(_)
  | Arrow(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Prod(_)
  | Sum(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypeMember(_)
  | Sig(_) => false
  };

let rec is_syn_plus = (ty: t): bool =>
  switch (ty |> written_term) {
  | Parens(x)
  | Projector(_, x) => is_syn_plus(x)
  | Unknown(SynSwitch) => true
  | Arrow(t1, t2) => is_syn(t1) && is_syn_plus(t2)
  | Poly(_, t) => is_syn(t)
  | TypAbs(_, t) => is_syn(t)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Deferral
  | Label(_)
  | Var(_)
  | Rec(_)
  | TypParamAp(_)
  | TypTuple(_)
  | List(_)
  | Prod(_)
  | Sum(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypeMember(_)
  | Sig(_) => false
  };

/* The elements of a tuple of two or more. Written bare as an argument, in
   `T(a, b)` or `e@<a, b>`, they are that many arguments, so a single tuple
   argument is written in its own parentheses: `T((a, b))`. */
let tuple_elements = (ty: t): option(list(TupleEntry.t(t))) =>
  switch (written_term(ty)) {
  | Prod([_, _, ..._] as ts) => Some(ts)
  | Prod([] | [_])
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Sum(_)
  | Deferral
  | Label(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | Poly(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_)
  | TypeMember(_) => None
  };
