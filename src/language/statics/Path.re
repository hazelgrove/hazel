let is_bound = (ctx, path) =>
  List.for_all(Typ.free_vars(path), ~f=Typ.is_bound(ctx));
let here = (ctx, { at, _ }: Known.t) =>
  Option.filter(at, ~f=is_bound(ctx));

/* What starts at [This] is by first names already. */
let by_first_name = (ctx, path) =>
  TypWalk.holds_this(path) ? path : Typ.canonical_path(ctx, path);

/* What is known of the thing [this], as it is known of a thing without a name. */
let relative = (~this: TyVar.t) =>
  Known.map_members(
    ~through=
      parts =>
        List.mem(
          TypWalk.mentioned_vars_in_parts(parts),
          this,
          ~equal=TyVar.equal,
        ),
    ~f=
      TypWalk.map_roots(path =>
        switch (path.term) {
        | Var(x) when TyVar.equal(x, this) => Typ.temp(Path(This))
        | _ => path
        }
      ),
  );

let of_var = ({ name, known, _ }: Ctx.var_entry): Known.t => {
  ...known,
  at: Some(Typ.temp(Var(name))),
};
/* In the eta question alone an omitted domain can be read at the
   callee's domain. An explicit annotation stays in the comparison.
   The projected function supplies the same information in a signature. */
let at_domain = (ctx, path, typ) =>
  switch (Typ.term_of(typ)) {
  | Arrow({ term: Unknown(Internal | SynSwitch), _ }, result) =>
    open Util.OptUtil.Syntax;
    let* fn = Typ.path_value_type(ctx, path());
    let* (input, _) = MatchedTyp.arrow(ctx, fn);
    Some(Typ.temp(Arrow(input, result)));
  /* Only an arrow with an omitted domain can borrow its callee's domain for eta checking. */
  | _ => None
  };

let of_literal = (a: Atom.t) => Known.at(Typ.temp(Path(Literal(a))));

let member = (e: Known.t, name) => {
  let it = Known.member(e, name);
  switch (e.at) {
  /* `•.m = •`, and so is what is known of a part by a path from it. */
  | Some(this) when Known.is_a_hole(this) =>
    Known.map(~f=path => Some(TypWalk.holds_this(path) ? this : path), it)
  | Some(this) => {
      ...Typ.resolved(~this, it),
      at: Some(Typ.project(~last=ModuleStep, this, [name])),
    }
  | None => it
  };
};

/* `τ/P` for what a function gives, where `P(•) = •`, and `P@<τ̄> = •` for a `?` in a τᵢ. */
let given = (ctx, result, path: option(Typ.t)): Known.t => {
  switch (here(ctx, result), path) {
  | (Some(shorter), Some({ term: Path(Call(_)), _ } as call)) => {
      ...result,
      at: Some(Typ.with_spelling(call, shorter)),
    }
  | (Some(_), _) => result
  | (None, _) => {
      ...result,
      at:
        Option.map(path, ~f=by_first_name(ctx))
        |> Option.exists(~f=Known.is_a_hole)
          ? Known.hole.at : path,
    }
  };
};
/* The argument has already been checked. Its entries and their types
   are in parameter order, with the labels inferred there. */
let call = (ctx, fn: Known.t, argument) => {
  let result = Typ.known_result(argument, fn);
  given(
    ctx,
    result,
    Option.map2(fn.at, argument, ~f=(p, q) =>
      Typ.temp(Path(Call(p, Typ.argument_path(q))))
    ),
  );
};
let instantiate = (ctx, fn: Known.t, ty) =>
  given(
    ctx,
    Known.result_of(fn),
    Option.map(fn.at, ~f=p => Typ.temp(Path(Instantiate(p, ty)))),
  );

let entries_of = (ctx, ty) =>
  switch (Typ.term_of(Typ.head(ctx, ty))) {
  | Prod(entries) => Some(List.map(entries, ~f=TupleEntry.value))
  /* Only tuples have entries. */
  | _ => None
  };
let result_in = (ctx, ty) =>
  switch (Typ.term_of(Typ.head(ctx, ty))) {
  | Arrow(left, ty) =>
    let inner =
      switch (TypWalk.parameter(left)) {
      | Some((x, node, input)) => Typ.under_argument(ctx, x, node, input)
      | None => ctx
      };
    Some((inner, ty));
  | Poly(params, ty) =>
    let (ctx, _, ty) = Typ.under_binder(ctx, params, ty);
    Some((ctx, ty));
  /* No other type is a function's. */
  | _ => None
  };
let entry_in = (i, ctx, ty) =>
  Option.bind(entries_of(ctx, ty), ~f=List.nth(_, i))
  |> Option.map(~f=ty => (ctx, ty));
let element_in = (ctx, ty) =>
  switch (Typ.term_of(Typ.head(ctx, ty))) {
  | List(ty) => Some((ctx, ty))
  /* No other type has elements. */
  | _ => None
  };

/* RULE (the page, §5). An entry with a label is one thing of a thing at P, as a member
   is: it has the path `P.l`, or that of what it is known to be. One by its position has
   none, and nor has an entry of a tuple that has no path. [ty]: the tuple's. */
let entry = (ctx, ty, k: Known.t, i): Known.t => {
  let it = Known.entry(k, i);
  switch (k.at, it.at) {
  | (Some(this), None) =>
    let label =
      switch (Typ.term_of(Typ.head(ctx, ty))) {
      | Prod(entries) =>
        Option.bind(List.nth(entries, i), ~f=TupleEntry.known_label_name)
      /* Only tuples have entries. */
      | _ => None
      };
    {
      ...it,
      at:
        Option.map(label, ~f=l => Typ.project(~last=ModuleStep, this, [l])),
    };
  | (None, _)
  | (_, Some(_)) => it
  };
};

/* What is known of the parts of a thing of type [ty] that are a [This] of their own,
   in the form that [parts] has: [f] of the type of each, in its scope, and of how to
   find it in what is known of such a thing. */
let own_parts =
    (
      ~f: (Ctx.t, Typ.t, Known.t => Known.t) => Known.t,
      ctx,
      ty,
      parts: Grammar.known_parts(IdTagged.IdTag.t),
    )
    : Known.t => {
  let one = (made, typ_in, part) =>
    Option.value_map(
      typ_in(ctx, ty), ~default=Known.nothing, ~f=((ctx, ty)) =>
      made(f(ctx, ty, part))
    );
  switch (parts) {
  | Entries(_) =>
    switch (entries_of(ctx, ty)) {
    | Some(tys) =>
      Known.entries(
        List.mapi(tys, ~f=(i, typ) => f(ctx, typ, entry(ctx, ty, _, i))),
      )
    | None => Known.nothing
    }
  | Result(parameter, _) =>
    switch (Typ.term_of(Typ.head(ctx, ty)), parameter) {
    | (Arrow(left, body), Some(x)) =>
      let (x, node, input) =
        Option.value(
          TypWalk.parameter(left),
          ~default=(x, Typ.temp(Var(x)), left),
        );
      let inner = Typ.under_argument(ctx, x, node, input);
      Known.result(
        ~parameter=x,
        f(
          inner,
          body,
          Typ.known_result(Some(Typ.at_argument(inner, node))),
        ),
      );
    /* Without a named parameter on an arrow head, the result does not depend on the argument. */
    | _ => one(k => Known.result(k), result_in, Known.result_of)
    }
  | Elements(_) => one(Known.elements, element_in, Known.element_of)
  /* The members are parts of the module itself. */
  | Members(_)
  | Nothing => Known.nothing
  };
};

let rec ascribed = (ctx, ty, k: Known.t): Known.t => {
  let hides = Typ.hides_members(ctx, ty);
  /* Once its holes are filled it can hide the thing, or not. */
  let is_open = lazy(!hides && Typ.hides_members(~by_a_hole=true, ctx, ty));
  let parts: Grammar.known_parts(_) =
    switch (k.parts) {
    | Entries(ks) =>
      switch (entries_of(ctx, ty)) {
      | Some(tys) when List.length(tys) == List.length(ks) =>
        Known.entries(List.map2_exn(tys, ks, ~f=ascribed(ctx))).parts
      | Some(_)
      | None =>
        Lazy.force(is_open)
          ? Known.entries(List.map(ks, ~f=_ => Known.hole)).parts : Nothing
      }
    | Members(_) when hides => Nothing
    | Members(ks) =>
      Lazy.force(is_open)
        ? Known.members(List.map(ks, ~f=((name, _)) => (name, Known.hole))).
            parts
        : k.parts
    /* A written type says nothing of what a function gives (§5). */
    | Result(_)
    | Elements(_)
    | Nothing => Nothing
    };
  let at =
    switch (k.at) {
    | Some(_) when hides => None
    | Some(p) =>
      Known.is_a_hole(p) || Lazy.force(is_open)
        ? Known.hole.at : Some(Typ.value_view(ctx, p, ty))
    | None => None
    };
  {
    at,
    parts,
  };
};

type export = ((string, Known.t), option(Typ.t));
let exported =
    (
      private_members: Ctx.TyVarMap.t(Known.t),
      entries: list((string, Ctx.var_entry)),
    ) =>
  List.map(
    entries,
    ~f=((label, entry)) => {
      let known =
        Option.is_none(entry.known.at) ? of_var(entry) : entry.known;
      let source =
        Option.value(
          Ctx.TyVarMap.find(private_members, entry.name),
          ~default=entry.known,
        );
      (
        (label, Typ.resolved(~this=Typ.temp(Var(entry.name)), known)),
        source.at,
      );
    },
  );

/* RULE (the page on holes, §4). What there is to say of a candidate, looked at alone. */
type choice =
  /* It is the one, and no hole was used for it. */
  | Is
  | Is_not
  /* It is, by a hole. */
  | Open;
let hole = Typ.temp(Unknown(Internal));
/* A hole in any part leaves the entire call argument open. */
let tuple_argument = (es, values) =>
  List.exists(values, ~f=Known.is_a_hole)
    ? hole : Typ.temp(Prod(TupleEntry.with_values(es, values)));
let choice_of: Compare.answer => choice =
  fun
  | Yes(by_a_hole) => Lazy.force(by_a_hole) ? Open : Is
  | No
  | Stopped => Is_not;
let and_ = (a, b) =>
  switch (a) {
  | Is => b()
  | Is_not => Is_not
  | Open =>
    switch (b()) {
    | Is_not => Is_not
    | Is
    | Open => Open
    }
  };
/* The first of the candidates that is not a no: what [name] says for a yes, and `•` if it
   is open. */
let first_of = (~is: 'a => choice, ~name: 'a => Typ.t, candidates) =>
  List.find_map(candidates, ~f=it =>
    switch (is(it)) {
    | Is => Some(name(it))
    | Is_not => None
    | Open => Some(hole)
    }
  );

/* The whole of a module written out can be its source. Each value
   must be the corresponding projection. The full signatures, including
   the type equations at that path, must fit in argument mode. */
let module_path =
    (ctx, ~holes: Sig.holes, exports: list(export), items, typ, k: Known.t) => {
  let fits = parent =>
    switch (Typ.path_value_type(ctx, parent)) {
    | None => Is_not
    | Some(given) =>
      let check = ty => {
        let (fit, used) =
          Compare.fits(
            ~seal=false,
            ~projections=true,
            ~holes,
            ctx,
            Known.at(parent),
            ty,
            given,
          );
        Compare.does_fit(fit) ? Lazy.force(used) ? Open : Is : Is_not;
      };
      switch (check(typ)) {
      | Open =>
        let items =
          Sig.map_values(items, ~f=(label, ty) =>
            at_domain(
              ctx,
              () => Typ.project(~last=ModuleStep, parent, [label]),
              ty,
            )
          );
        check(Typ.temp(Sig(Closed(ClosedSig.of_items(items)))));
      | (Is | Is_not) as is => is
      };
    };
  let rec check = (parent, open_, rest: list(export)) =>
    switch (rest) {
    | [(_, Some(p)), ...rest] when Known.is_a_hole(p) =>
      check(parent, true, rest)
    | [((name, _), Some(source)), ...rest] =>
      let spelling = Typ.written_spelling(ctx, source);
      switch (Typ.term_of(spelling)) {
      | Path(Select(p, ModuleStep, { term: Label(label), _ }))
          when
            String.equal(name, label)
            && !TypWalk.holds_this(p)
            && is_bound(ctx, p) =>
        let q =
          Option.value_or_thunk(parent, ~default=() => by_first_name(ctx, p));
        let projection =
          phys_equal(source, spelling)
            ? Is : choice_of(Compare.paths(ctx, source, spelling));
        switch (
          and_(projection, () =>
            Option.is_none(parent)
              ? Is : choice_of(Compare.paths(ctx, p, q))
          )
        ) {
        | Is_not => None
        | Is => check(Some(q), open_, rest)
        | Open => check(Some(q), true, rest)
        };
      /* Any export whose spelling is not a same-named bound module projection cannot witness the module's source. */
      | _ => None
      };
    | [_, ..._] => None
    | [] =>
      switch (parent) {
      | None => open_ ? Some(hole) : None
      | Some(p) =>
        first_of(
          ~is=q => and_(open_ ? Open : Is, () => fits(q)),
          ~name=Fn.id,
          [p],
        )
      }
    };
  let at =
    List.length(exports)
    == List.length(Sig.value_names(Sig.members(items)))
      ? check(None, holes.values || holes.types, exports) : None;
  {
    ...k,
    at,
  };
};

type place = Known.place;
let compare_places = Known.compare_places;
let same_place = List.equal(String.equal);
/* What is at a place, by its first name. */
let first_named = (ctx, (path, place: place)) => (
  by_first_name(ctx, path),
  place,
);

/* `[·]` is no name that a scope hides: it ends nowhere. */
let names =
  List.filter_map(~f=(it: Grammar.hidden(_)) =>
    Option.some_if(!Thing.equal(it.thing, Some_hidden), it.name)
  );
let speaks_of = (own, ty) =>
  List.exists(TypWalk.hidden_in(ty), ~f=(it: Grammar.hidden(_)) =>
    List.mem(own, it.name, ~equal=TyVar.equal)
  );

/* Whether a path is made from others. */
let rec is_made = (path: Typ.t) =>
  switch (path.term) {
  | Path(Call(_) | Instantiate(_)) => true
  | Path(Select(p, _, _)) => is_made(p)
  /* A name. */
  | _ => false
  };

let rec after = (prefix: place, place: place) =>
  switch (prefix, place) {
  | ([], rest) => Some(rest)
  | ([x, ...prefix], [y, ...place]) when String.equal(x, y) =>
    after(prefix, place)
  | ([_, ..._], _) => None
  };

/* RULE (the page, §6, two ends). What a module says of a member that is made from
   others, as `Z : ρ@F(ζ.K)`, calls these by places of its own. To ask which thing
   `ζ.K` is ends, as it goes through no second name and through nothing that is
   made: so only a part of the thing is asked next. With `{ module Z = F(n) }`, where
   Z has a member K that is n, it is not said that Z is `F(ζ.Z.K)`.

   Whether [place] is such a place. [made]: where things are that are made. */
let is_direct = (~made: list(place), ~is_second_name, place) => {
  let goes_through = other =>
    switch (after(other, place)) {
    | Some([_, ..._]) => true
    | Some([])
    | None => false
    };
  let rec ways = (way: place) =>
    switch (way) {
    | []
    | [_] => []
    | [_, ...above] => [List.rev(above), ...ways(above)]
    };
  List.is_empty(made)
  || !List.exists(made, ~f=goes_through)
  && !List.exists(ways(List.rev(place)), ~f=is_second_name);
};

/* How near what names a thing is: how many signatures are around the one that does,
   itself too, so that it is the same number for what stands further inside. */
type nearness = int;
let not_named: nearness = 0;
let anywhere: nearness = 1;

/* A part of the result that is a [This] of its own, or the whole. It has a name in
   [scope], [self], at which its type is read. */
type part = {
  self: TyVar.t,
  scope: Ctx.t,
  known: Known.t,
};
let part_in = (~inside=?, ctx, typ, k): part => {
  let self =
    switch (inside) {
    | None => TyVar.at("", PathRoot(Id.invalid))
    | Some({ self, _ }) =>
      TyVar.at(TyVar.written(self) ++ "'", PathRoot(Id.invalid))
    };
  {
    self,
    scope:
      Ctx.extend(
        ctx,
        VarEntry({
          name: self,
          id: Id.invalid,
          typ,
          custom_statics: None,
          known: k,
        }),
      ),
    known: k,
  };
};
let path_in = ({ self, _ }: part, place) =>
  Typ.project(~last=ModuleStep, Typ.temp(Var(self)), place);
let typ_in = (part, place) =>
  Typ.path_value_type(part.scope, path_in(part, place));

/* Where a type stands that is the type of a thing in the result, of which this is
   known. */
type spot = {
  part,
  place,
  known: Known.t,
};
let whole = (part: part) => {
  part,
  place: [],
  known: part.known,
};
let member_of = ({ part, place, known }, name) => {
  part,
  place: place @ [name],
  known: Known.member(known, name),
};
/* What a function gives there, an entry or an element: a part of its own. */
let part_of = ({ part: inside, place, known }, typ_of_part, known_of_part) => {
  let k = known_of_part(known);
  if (Known.is_nothing(k)) {
    None;
  } else {
    typ_in(inside, place)
    |> Option.bind(~f=typ_of_part(inside.scope))
    |> Option.map(~f=((ctx, typ)) => whole(part_in(~inside, ctx, typ, k)));
  };
};

/* What can name things by the places below [at], by what it is called itself: a
   signature around a type, or [This] for what is known of a part. A thing can be at
   many more places than there are things, so [places] are found as they are asked for,
   in their order, and only for one of the [things]. */
type namer = {
  near: nearness,
  at: spot,
  is_this: bool,
  things: Lazy.t(list((Typ.t, place))),
  places: Sequence.t((Typ.t, place)),
};
/* [signatures]: how many are around a type. [namers]: the nearest first. */
type around = {
  signatures: int,
  namers: list(namer),
};
let nothing_around = {
  signatures: 0,
  namers: [],
};
/* Inside of a signature, with its spot if it is the type of a thing in the result. */
let in_signature = (ctx, { signatures, namers }, spot) => {
  let signatures = signatures + 1;
  let namer = at => {
    near: signatures,
    at,
    is_this: false,
    things:
      lazy(List.map(Known.first_places(at.known), ~f=first_named(ctx))),
    places: Sequence.map(Known.places(at.known), ~f=first_named(ctx)),
  };
  {
    signatures,
    namers: Option.to_list(Option.map(spot, ~f=namer)) @ namers,
  };
};

/* The member at [place] below what names it, or its type T: `ζ′.K` inside of a
   signature. */
let name_at = ({ signatures, _ }, { near, at, is_this, _ }, ~typ=?, place) => {
  let owner_and_type = owner =>
    switch (typ) {
    | Some(name) => Typ.project(owner, [name])
    | None => owner
    };
  let member = root =>
    Typ.temp(
      TypeMember({
        up: signatures - near,
        root,
      }),
    );
  switch (place) {
  | _ when is_this =>
    let this = Typ.temp(Path(This));
    Some(
      owner_and_type(Typ.project(~last=ModuleStep, this, at.place @ place)),
    );
  | [first, ...rest] =>
    Some(
      owner_and_type(
        Typ.project(~last=ModuleStep, member(ValueRoot(first)), rest),
      ),
    )
  /* The module of a signature has no name in it. */
  | [] => Option.map(typ, ~f=name => member(TypeRoot(name)))
  };
};

/* The names that have ended which these types speak of, or the entry of one that
   is spoken of, with those [found] already. Of a name that is found, its entry is
   gone through. */
let rec with_ended_in = (found, tys: list(Typ.t)) =>
  List.concat_map(tys, ~f=TypWalk.hidden_in)
  |> List.fold(~init=found, ~f=(found, it: Grammar.hidden(_)) =>
       Ctx.TyVarMap.mem(found, it.name)
         ? found
         : with_ended_in(
             Ctx.TyVarMap.set(found, ~key=it.name, ~data=()),
             [it.typ, ...Known.paths(it.known)],
           )
     );

/* Those that a scope speaks of. VALID for good: they are written in its entries.
   A scope has those of the one that it extends, so each entry is gone through once. */
let ended_in_scope: Util.PhysMemo.t(list(Ctx.entry), Ctx.TyVarMap.t(unit)) =
  Util.PhysMemo.create();
let rec ended_in_scope_of = (entries: list(Ctx.entry)) =>
  switch (entries) {
  | [] => Ctx.TyVarMap.empty
  | [entry, ...rest] =>
    Util.PhysMemo.find_or_add(ended_in_scope, entries, ~compute=() =>
      with_ended_in(
        ended_in_scope_of(rest),
        switch (entry) {
        | VarEntry({ typ, known, _ }) => [typ, ...Known.paths(known)]
        | TVarEntry({ kind: Singleton(ty), _ }) => [ty]
        | TVarEntry({ kind: Abstract | Called(_), _ })
        | ConstructorEntry(_)
        | TheoremEntry(_)
        | LivelitEntry(_) => []
        },
      )
    )
  };

/* Those of these names that neither the scope nor the expected type speaks of: they
   are from inside, as a type has its names from these or from what is hidden there. */
let from_inside = (ctx, ~ana) => {
  let outside =
    lazy(with_ended_in(ended_in_scope_of(Ctx.type_scope(ctx)), [ana]));
  List.filter(~f=x => !Ctx.TyVarMap.mem(Lazy.force(outside), x));
};

/* Deferring arguments makes a function too. Only the parts of its
   result that still name the parameter need it at the next call. */
let function_result = (~bound, returned) => {
  let bound =
    Option.filter(bound, ~f=x =>
      List.mem(
        TypWalk.mentioned_vars_in_known(returned),
        x,
        ~equal=TyVar.equal,
      )
    );
  Known.result(~parameter=?bound, returned);
};

/* A function has the path of the function it calls exactly where the
   two give equal paths at a fresh argument. The callee must be outside. */
let function_path =
    (
      ~outer,
      ~inner,
      ~pat,
      ~parameter,
      ~input,
      ~typ,
      ~bound,
      ~body: Known.t,
      returned,
    ) => {
  let known = function_result(~bound, returned);
  let candidate =
    Option.bind(body.at, ~f=result =>
      switch (Typ.term_of(Typ.written_spelling(inner, result))) {
      | Path(Call(f, _)) => Some(f)
      /* Only a call path can be an eta-expanded call to a function. */
      | _ => None
      }
    );
  switch (candidate, body.at) {
  /* Filling this hole may supply the forwarded path. */
  | _ when Known.is_hole(body) => {
      ...known,
      at: Known.hole.at,
    }
  | (Some(f), Some(result))
      when
        is_bound(outer, f)
        && List.is_empty(
             from_inside(outer, ~ana=typ, names(TypWalk.hidden_in(f))),
           ) =>
    let typ =
      switch (Pat.strip_wrappers(pat).term) {
      | Var(_) => Option.value(at_domain(inner, () => f, typ), ~default=typ)
      /* Only a bare variable parameter forwards a single argument without changing its domain shape. */
      | _ => typ
      };
    switch (Definition.argument(inner, input, parameter())) {
    | Some(argument) =>
      switch (Compare.eta(inner, ~parameter=argument, ~body=result, ~typ, f)) {
      | Yes(holes) when !Lazy.force(holes) => {
          ...known,
          at: Some(f),
        }
      | Yes(_) => {
          ...known,
          at: Known.hole.at,
        }
      | No
      | Stopped => known
      }
    | None => known
    };
  | _ => known
  };
};

/* A vector, as the start of a path. */
let vector = (thing, ~typ, ~known): Typ.t =>
  Typ.temp(
    Path(
      Hidden({
        name: Thing.name(thing),
        thing,
        typ,
        known,
      }),
    ),
  );
/* A call of a function that is just being defined, as `g(n)`, has no type yet, and no
   path. It is this beside the other branches: a thing of type `?` that is not `•`. */
let unfinished_name = TyVar.of_written("");
let unfinished = (~typ): Known.t =>
  vector(One(unfinished_name), ~typ, ~known=Known.nothing) |> Known.at;
let is_unfinished = path =>
  List.exists(TypWalk.hidden_in(path), ~f=(it: Grammar.hidden(_)) =>
    TyVar.equal(it.name, unfinished_name)
  );

/* A type of what is gone, where nothing asks for it. */
let rec forget =
        (~left=_ => Typ.temp(Unknown(Internal)), ctx, ~is_gone, ty: Typ.t)
        : Typ.t => {
  let go = forget(~left, ctx, ~is_gone);
  if (!is_gone(ty)) {
    ty;
  } else {
    switch (Typ.head_and_args(ty)) {
    | ({ term: Path(_), _ } as path, _) when is_gone(path) => left(path)
    /* What is made of it can have a head that has nothing of it. */
    | (_, [_, ..._])
    | ({ term: ProdExtension(_) | ProdProjection(_), _ }, []) =>
      let head = Typ.folded_head(ctx, ty);
      Typ.fast_equal(head, ty) ? TypWalk.map_parts(go, ty) : go(head);
    | (_, []) => TypWalk.map_parts(go, ty)
    };
  };
};

/* RULE (the page, §6). What all of these things know, joined, where
   [typ] is what their types are joined to.

   The path of all at one place: P if all have it, or what they are joined to
   ([Typ.join_paths]). None if one has none, or two of them are different. Else `•`, if
   two are joined by a hole, or if one is `•` and the others are a thing from outside: it
   is that one or another.

   What a branch hides is never `•`, as its types are hidden whatever the others have. A
   thing of type `?` beside it, `•` or [unfinished], is its gap. Of two that are one only
   by a hole it is not known which it is, `[·]`.

   Two members are one thing in the whole if they are in each, whatever name each has
   for it: read at one self, a member is known by the first one that it is the same as
   in all.

   A tuple's entries, a result and an element know only of themselves. */
let rec join =
        (~joining: Typ.joining, ~branching=?, ctx, typ, ks: list(Known.t))
        : Known.t => {
  let is_from_a_branch = path =>
    Option.exists(branching, ~f=id =>
      List.exists(TypWalk.hidden_in(path), ~f=(it: Grammar.hidden(_)) =>
        Thing.is_of(id, it.thing)
      )
    );
  let joined = (ctx, paths) => {
    let is_hidden = path => is_from_a_branch(path) || Typ.has_a_gap(path);
    let has_hidden = List.exists(paths, ~f=is_hidden);
    let has_no_type = path =>
      Typ.path_value_type(ctx, path)
      |> Option.exists(~f=ty => Typ.is_unknown(Typ.head(ctx, ty)));
    let is_a_gap = path =>
      Known.is_a_hole(path)
      || Typ.is_some_hidden(path)
      || has_hidden
      && !is_hidden(path)
      && has_no_type(path);
    let (gaps, paths) = List.partition_tf(paths, ~f=is_a_gap);
    let part = (t, u) =>
      Typ.meet(~joining, ctx, t, u) |> Option.value(~default=t);
    let rec go = (~is_open, before, paths) =>
      switch (paths) {
      | [] => Some(is_open ? hole : before)
      | [p, ...paths] =>
        let both = () => Typ.join_paths(~part, ~joining, ctx, p, before);
        switch (choice_of(Compare.paths(~branching?, ctx, p, before))) {
        | Is_not => None
        | Is => go(~is_open, both(), paths)
        | Open when is_from_a_branch(p) || is_from_a_branch(before) =>
          go(~is_open, Typ.some_hidden(ctx, p), paths)
        | Open when has_hidden => go(~is_open, both(), paths)
        | Open => go(~is_open=true, before, paths)
        };
      };
    switch (paths) {
    | [] =>
      List.find(gaps, ~f=Typ.is_some_hidden)
      |> Option.first_some(_, Some(hole))
    /* A hole can still be filled with what a branch hides, beside which it is a gap. */
    | [_, ..._] when !has_hidden && List.exists(paths, ~f=is_unfinished) =>
      !List.is_empty(gaps) && List.for_all(paths, ~f=is_unfinished)
        ? Some(hole) : None
    | [p, ...paths] =>
      go(~is_open=!List.is_empty(gaps) && !has_hidden, p, paths)
    };
  };
  let at =
    Option.all(List.map(ks, ~f=(k: Known.t) => k.at))
    |> Option.bind(~f=joined(ctx));
  let each = part => List.map(ks, ~f=part);
  /* By the first that knows of its parts, preferring a parameterized
     result over an unparameterized one so later branches still rename
     their parameter into scope. What another does not know, or knows of
     a thing of another form, is nothing. */
  let first_parts =
    List.find_map(ks, ~f=(k: Known.t) =>
      switch (k.parts) {
      | Nothing => None
      | (Entries(_) | Members(_) | Result(_) | Elements(_)) as parts =>
        Some(parts)
      }
    );
  let parts =
    switch (first_parts) {
    | Some(Result(None, _)) =>
      List.find_map(ks, ~f=(k: Known.t) =>
        switch (k.parts) {
        | Result(Some(_), _) as parts => Some(parts)
        | Result(None, _)
        | Entries(_)
        | Members(_)
        | Elements(_)
        | Nothing => None
        }
      )
      |> Option.first_some(_, first_parts)
    | Some(
        Result(Some(_), _) | Entries(_) | Members(_) | Elements(_) | Nothing,
      )
    | None => first_parts
    };
  let made: Known.t =
    switch (parts) {
    | Some((Entries(_) | Result(_) | Elements(_)) as parts) =>
      own_parts(ctx, typ, parts, ~f=(ctx, ty, part) =>
        join(~joining, ~branching?, ctx, ty, each(part))
      )
    | Some(Members(_)) =>
      let join = join(~joining, ~branching?);
      join_members(~join, ~joined, ~branching, ctx, typ, ks);
    | Some(Nothing)
    | None => Known.nothing
    };
  {
    at,
    parts: made.parts,
  };
}
and join_members = (~join, ~joined, ~branching, ctx, typ, ks): Known.t => {
  let self = TyVar.at("", PathRoot(Id.invalid));
  let ctx =
    Ctx.extend(
      ctx,
      VarEntry({
        name: self,
        id: Id.invalid,
        typ,
        custom_statics: None,
        known: Known.nothing,
      }),
    );
  let project = Typ.project(~last=ModuleStep);
  let at = project(Typ.temp(Var(self)));
  let wholes = List.map(ks, ~f=Typ.resolved(~this=at([])));
  /* What the member at a place is, as this one says. */
  let thing = (k: Known.t, place) =>
    List.fold(
      place,
      ~init=(k, Option.value(k.at, ~default=at([]))),
      ~f=((k, path), name) => {
        let k = Known.member(k, name);
        (k, Option.value(k.at, ~default=project(path, [name])));
      },
    )
    |> snd;
  let rec places_in = (way, k: Known.t): list(place) =>
    switch (k.parts) {
    | Members(ks) =>
      List.concat_map(
        ks,
        ~f=((name, k)) => {
          let way = [name, ...way];
          [List.rev(way), ...places_in(way, k)];
        },
      )
    /* Only a module has a name for itself, by which its types speak of its members. */
    | Nothing
    | Entries(_)
    | Result(_)
    | Elements(_) => []
    };
  /* Those that a path speaks of, which can be first ones that say nothing. */
  let rec place_of = (path: Typ.t): option(place) =>
    switch (path.term) {
    | Var(x) when TyVar.equal(x, self) => Some([])
    | Path(Select(p, ModuleStep, { term: Label(name), _ })) =>
      Option.map(place_of(p), ~f=place => place @ [name])
    /* It starts at another thing, or is made by a call. */
    | _ => None
    };
  let mentioned = k =>
    List.concat_map(
      Known.paths(k),
      ~f=path => {
        let found = ref([]);
        TypWalk.each(
          path =>
            Option.iter(place_of(path), ~f=place =>
              found := [place, ...found^]
            ),
          path,
        );
        found^;
      },
    );
  let things =
    List.concat_map(wholes, ~f=k => places_in([], k) @ mentioned(k))
    |> List.dedup_and_sort(~compare=compare_places)
    |> List.filter(~f=place => !List.is_empty(place))
    |> List.map(~f=place => (place, List.map(wholes, ~f=thing(_, place))));
  let is_one = (ps, qs) =>
    List.fold(List.zip_exn(ps, qs), ~init=Is, ~f=(is, (p, q)) =>
      and_(is, () =>
        Known.is_a_hole(p) || Known.is_a_hole(q)
          ? Open
          : Typ.fast_equal(p, q)
              ? Is : choice_of(Compare.paths(~branching?, ctx, p, q))
      )
    );
  let is_of_self = path =>
    List.mem(Typ.free_vars(path), self, ~equal=TyVar.equal);
  /* These have no path that all have, so they are none from outside: where a hole says
     which one it is, that is `[·]`. */
  let if_known = (ps, path) =>
    Known.is_a_hole(path)
      ? List.find(ps, ~f=p => !Known.is_a_hole(p))
        |> Option.value_map(
             ~default=hole,
             ~f=
               Typ.some_hidden(ctx, ~ended=forget(ctx, ~is_gone=is_of_self)),
           )
      : path;
  let first = (~may_be=_ => true, ps) =>
    first_of(
      things,
      ~is=((place, qs)) => may_be(place) ? is_one(ps, qs) : Is_not,
      ~name=((place, _)) => at(place),
    )
    |> Option.map(~f=if_known(ps));
  let is_direct =
    is_direct(
      ~made=
        List.filter_map(things, ~f=((place, ps)) =>
          Option.some_if(List.exists(ps, ~f=is_made), place)
        ),
      ~is_second_name=place =>
      List.find(things, ~f=((at, _)) => same_place(at, place))
      |> Option.bind(~f=((_, ps)) => first(ps))
      |> Option.exists(~f=first => !Typ.equal(first, at(place)))
    );
  let rec path = (first, ps: list(Typ.t)): option(Typ.t) =>
    if (List.exists(ps, ~f=is_of_self)) {
      Option.first_some(first(ps), by_parts(ps));
    } else {
      Option.first_some(joined(ctx, ps), first(ps));
    }
  /* How the thing is made. */
  and by_parts = ps => {
    let path = path(first(~may_be=is_direct));
    /* What each has at one step, if all are made by such a one. */
    let step = of_one => Option.all(List.map(ps, ~f=of_one));
    let made = (parts, step): Typ.t =>
      List.exists(parts, ~f=Known.is_a_hole) ? hole : Typ.temp(Path(step));
    let calls =
      step(p =>
        switch (p.term) {
        | Path(Call(f, x)) => Some((f, x))
        | _ => None
        }
      );
    let members =
      step(p =>
        switch (p.term) {
        | Path(Select(p, kind, { term: Label(l), _ } as name)) =>
          Some((p, (kind, name, l)))
        | _ => None
        }
      );
    switch (calls, members, ps) {
    | (Some(calls), _, _) =>
      let (fs, xs) = List.unzip(calls);
      /* A tuple cannot itself be a member path. Join its corresponding
         entries, each of which can have a place of its own. */
      let rec argument = (xs: list(Typ.t)) =>
        switch (xs) {
        | [{ term: Prod(es), _ }, ..._] =>
          let entries = (x: Typ.t) =>
            switch (x.term) {
            | Prod(ys)
                when
                  List.equal(
                    (a, b) =>
                      Option.value(
                        TupleEntry.labels_agree(a, b),
                        ~default=false,
                      ),
                    es,
                    ys,
                  ) =>
              Some(List.map(ys, ~f=TupleEntry.value))
            | _ => None
            };
          Option.all(List.map(xs, ~f=entries))
          |> Option.bind(~f=rows =>
               Option.all(List.map(List.transpose_exn(rows), ~f=argument))
             )
          |> Option.map(~f=tuple_argument(es));
        | _ => path(xs)
        };
      Option.map2(path(fs), argument(xs), ~f=(f, x) =>
        made([f, x], Call(f, x))
      );
    | (_, Some([(_, (kind, name, l)), ..._] as members), _)
        when
          List.for_all(members, ~f=((_, (_, _, r))) => String.equal(l, r)) =>
      Option.map(path(List.map(members, ~f=fst)), ~f=p =>
        made([p], Select(p, kind, name))
      )
    | (_, _, [p, ..._]) =>
      switch (is_one(ps, List.map(ps, ~f=_ => p))) {
      | Is => Some(p)
      | Is_not => None
      | Open => Some(if_known(ps, hole))
      }
    | (_, _, []) => None
    };
  };
  /* The first place of the thing, one that is direct before others. */
  let first = ps =>
    Option.first_some(first(~may_be=is_direct, ps), first(ps));
  /* [implied]: what the path of the thing around says of it already. */
  let rec go = (way, implied, ks: list(Known.t)): Known.t => {
    let place = List.rev(way);
    let found =
      if (List.is_empty(place)) {
        None;
      } else {
        let ps = List.map(wholes, ~f=thing(_, place));
        switch (path(first, ps)) {
        | Some(path) when Typ.equal(path, at(place)) => by_parts(ps)
        | found => found
        };
      };
    /* Its own place says nothing of it: that comes first where the two are not one,
       as `P.s` is for `P : {let s = 0}` and `P : {let s : Int}`. */
    let at =
      Option.filter(found, ~f=path =>
        !Typ.equal(path, implied) && !Typ.equal(path, at(place))
      );
    let implied = Option.value(at, ~default=implied);
    let names =
      List.concat_map(ks, ~f=(k: Known.t) =>
        switch (k.parts) {
        | Members(ks) => List.map(ks, ~f=fst)
        | Nothing
        | Entries(_)
        | Result(_)
        | Elements(_) => []
        }
      )
      |> List.fold(~init=[], ~f=(names, name) =>
           List.mem(names, name, ~equal=String.equal)
             ? names : [name, ...names]
         )
      |> List.rev;
    let parts =
      if (!List.is_empty(names)) {
        List.map(names, ~f=name =>
          (
            name,
            go(
              [name, ...way],
              project(implied, [name]),
              List.map(ks, ~f=Known.member(_, name)),
            ),
          )
        )
        |> Known.members;
      } else {
        switch (
          Typ.path_value_type(ctx, project(Typ.temp(Var(self)), place))
        ) {
        | Some(typ) =>
          let without_path = (k: Known.t): Known.t =>
            Known.is_hole(k)
              ? k
              : {
                ...k,
                at: None,
              };
          join(ctx, typ, List.map(ks, ~f=without_path));
        | None => Known.nothing
        };
      };
    {
      at,
      parts: parts.parts,
    };
  };
  relative(~this=self, go([], at([]), wholes));
};

type branches = {
  joining: Typ.joining,
  branching: Id.t,
  outside: list(Typ.leaving),
};
let joining = (~branching=?, ctx) =>
  Typ.joining(~branching?, ctx, ~known=(~joining, ctx, typ, a, b) =>
    join(~joining, ~branching?, ctx, typ, [b, a])
  );

/* RULE (the page, §6, branches). What the branch at [place] hides is a vector outside,
   with gaps for all the others, also in the entry of another such thing and in what is
   known. */
let outside = (ctx, ~branching, ~of_, ~hidden, place, ty): Typ.leaving => {
  let made = Ctx.TyVarMap.empty |> ref;
  let through = Known.made();
  let rec typ = ty =>
    speaks_of(hidden, ty)
      ? TypWalk.map_roots(
          path =>
            switch (path.term) {
            | Path(Hidden(it))
                when List.mem(hidden, it.name, ~equal=TyVar.equal) =>
              at_place(it)
            | _ => path
            },
          ty,
        )
      : ty
  and known = k => Known.map(~made=through, ~f=path => Some(typ(path)), k)
  and at_place = (it: Grammar.hidden(_)) =>
    switch (Ctx.TyVarMap.find(made^, it.name)) {
    | Some(path) => path
    | None =>
      let path =
        Thing.at_place(~branching, ~of_, place, it.thing)
        |> vector(~typ=typ(it.typ), ~known=known(it.known));
      made := Ctx.TyVarMap.set(made^, ~key=it.name, ~data=path);
      path;
    };
  let known = k =>
    Known.is_nothing(k) && Typ.is_unknown(Typ.head(ctx, ty))
      ? unfinished(~typ=ty) : known(k);
  {
    typ,
    known,
  };
};
let branches = (ctx, ~ana, ~branching, es: list((Typ.t, Known.t))): branches => {
  let hidden =
    List.concat_map(es, ~f=((ty, k)) => [ty, ...Known.paths(k)])
    |> List.concat_map(~f=TypWalk.hidden_in)
    |> TypWalk.with_entries
    |> names
    |> from_inside(ctx, ~ana);
  {
    joining: joining(~branching, ctx),
    branching,
    outside:
      List.mapi(es, ~f=(i, (ty, _)) =>
        outside(ctx, ~branching, ~of_=List.length(es), ~hidden, i, ty)
      ),
  };
};
let common = (~branches=?, ctx, typ, ks: list(Known.t)) =>
  switch (ks) {
  | [] => Known.nothing
  | [k] => Option.exists(k.at, ~f=is_unfinished) ? Known.nothing : k
  | [_, _, ..._] =>
    switch (branches) {
    | Some({ joining, branching, _ }) =>
      join(~joining, ~branching, ctx, typ, ks)
    /* The things of a list are no branches: each is what it is alone. */
    | None => join(~joining=joining(ctx), ctx, typ, ks)
    }
  };

let bind = (~ctx, ~scope, names) =>
  List.fold(names, ~init=Ctx.TyVarMap.empty, ~f=(map, (x, k)) =>
    switch (Ctx.lookup_var_named(scope, x)) {
    | Some({ name, _ }: Ctx.var_entry) =>
      let k =
        Known.map(k, ~f=path => Some(by_first_name(ctx, path)))
        |> relative(~this=name);
      Known.is_nothing(k) ? map : Ctx.TyVarMap.set(map, ~key=name, ~data=k);
    | None => map
    }
  );

/* RULE (the page, §3 on holes and §6, two ends). How a thing with a name that is not
   there any more is written in a type of [whole], of whose parts [k] is known: by a
   member that is it. [in_type], for a type at a place, and [of_path] go through the
   types that are written there, and [lost] has those for which there is no member.

   This is asked wherever a scope ends in a type: at the end of a module that is
   written out, whose members had names, and of a function or an element of a list.
   Where a `let` ends, the thing keeps its hidden name, and is known by it.

   Of the signatures around the type, the nearest that has a member for it decides;
   among the members of that one a shorter way comes first, then the names. For a
   path that is made from others, as `F(n)`, a member for a part of it is one for it,
   and one for the whole comes first. Ends come from the inside out: when a signature
   ends all of its members are known, and what it named stays named. So a spelling
   depends on where the type stands and on the members of the signatures around it,
   and not on where a name ended or on what is outside.

   This holds below a result, an entry and an element as well ([part]): what a function
   gives has a member that is `n` at every call, `fun n -> fun i -> {module K = n; …}`.

   [own]: the hidden names that have ended. [thing]: a path in which the names of
   members stand for these. */
let naming = (ctx, ~own, ~thing=Fun.id, ()) => {
  let head_at = (part, place) =>
    Option.map(typ_in(part, place), ~f=ty =>
      Typ.term_of(Typ.head(part.scope, ty))
    );
  let same = Typ.same_path(~same_type=Typ.equal_up_to_aliases(ctx));
  /* Whether what is known at a place is the thing. One that is `•` can be it, or one
     with a gap. */
  let is_thing = (path, p): choice =>
    if (Known.is_a_hole(p)) {
      Open;
    } else if (Typ.has_a_gap(p)) {
      switch (choice_of(Compare.paths(ctx, p, path))) {
      | Is_not => Is_not
      | Is
      | Open => Open
      };
    } else {
      same(p, path) ? Is : Is_not;
    };
  let has = (name, part: part, place) =>
    switch (head_at(part, place)) {
    | Some(Unknown(_)) => true
    | Some(Sig(s)) =>
      let items = Sig.items(s);
      Option.is_some(Sig.find_value(Sig.members(items), name))
      || Sig.holes(items).values;
    /* No other type has members. */
    | _ => false
    };
  let as_member = (name, part, place, is) =>
    switch (is) {
    | Open when !has(name, part, place) => Is_not
    | Is
    | Is_not
    | Open => is
    };
  /* Whether the thing at a place is this one, itself or as a member of what is there. */
  let rec is_at = (part: part, way: place, path: Typ.t): choice => {
    let place = List.rev(way);
    let known = List.fold(place, ~init=part.known, ~f=Known.member);
    let itself =
      Option.value_map(known.at, ~default=Is_not, ~f=p =>
        is_thing(path, by_first_name(ctx, p))
      );
    switch (itself, path.term, way) {
    | (
        Is_not,
        Path(Select(p, ModuleStep, { term: Label(name), _ })),
        [last, ...above],
      )
        when String.equal(name, last) =>
      as_member(name, part, List.rev(above), is_at(part, above, p))
    | _ => itself
    };
  };
  /* The places below it where a thing is, itself or as a member of what is there, a
     shorter way first and then by the names. */
  let rec places_of =
          (
            { at: { part, place, _ }, things, places, _ } as namer,
            path: Typ.t,
          )
          : Sequence.t((place, choice)) => {
    let itself = {
      let is = is_at(part, List.rev(place), path);
      switch (is) {
      | Is_not => Sequence.empty
      | Is
      | Open => Sequence.singleton(([], is))
      };
    };
    let is_there = ((p, below)) =>
      switch (is_thing(path, p)) {
      | Is_not => None
      | Is
      | Open when List.is_empty(below) => None
      | (Is | Open) as is => Some((below, is))
      };
    let here =
      List.exists(Lazy.force(things), ~f=it => Option.is_some(is_there(it)))
        ? Sequence.filter_map(places, ~f=is_there) : Sequence.empty;
    let below =
      switch (path.term) {
      | Path(Select(p, ModuleStep, { term: Label(name), _ })) =>
        let members =
          Sequence.filter_map(places_of(namer, p), ~f=((below, is)) =>
            switch (as_member(name, part, place @ below, is)) {
            | Is_not => None
            | (Is | Open) as is => Some((below @ [name], is))
            }
          );
        Sequence.merge_with_duplicates(
          here, members, ~compare=((a, _), (b, _)) =>
          compare_places(a, b)
        )
        |> Sequence.concat_map(
             ~f=
               fun
               | Sequence.Merge_with_duplicates_element.Left(it)
               | Right(it) => Sequence.singleton(it)
               | Both(here, member) => Sequence.of_list([here, member]),
           );
      /* No other step leads to a member. */
      | _ => here
      };
    Sequence.append(itself, below);
  };
  /* The same argument can occur at different parameter types. Keep the
     expected type at each candidate scope as we descend the tuple. */
  let inputs_of = (around, fn) =>
    List.filter_map(around.namers, ~f=({ at: { part, _ }, _ }) =>
      Typ.path_value_type(part.scope, fn)
      |> Option.bind(~f=MatchedTyp.arrow(part.scope))
      |> Option.map(~f=((input, _)) => (part, input))
    );
  /* Index each candidate once, even for a wide tuple. A shorter
     candidate stops constraining the remaining entries. */
  let inputs_by_entry = inputs => {
    let products =
      List.filter_map(inputs, ~f=((part, ty)) =>
        Option.map(entries_of(part.scope, ty), ~f=ts =>
          (part, Array.of_list(ts))
        )
      );
    i =>
      List.filter_map(products, ~f=((part, ts)) =>
        i < Array.length(ts) ? Some((part, ts[i])) : None
      );
  };
  let takes_argument = (inputs, { scope, _ } as part, place) => {
    let expected = List.Assoc.find(inputs, part, ~equal=phys_equal);
    switch (expected, typ_in(part, place)) {
    | (Some(expected), Some(given)) =>
      let (fit, by_a_hole) =
        Compare.fits(
          ~seal=false,
          ~holes=Sig.no_holes,
          scope,
          Known.at(path_in(part, place)),
          given,
          expected,
        );
      Compare.does_fit(fit) ? Lazy.force(by_a_hole) ? Open : Is : Is_not;
    /* What is no function, or no thing, is an error of its own. */
    | _ => Is
    };
  };
  /* `σ′@ζ.K` shows T if T is abstract in `σ′`. One that comes back to itself
     through its module is a definition, and is shown by the same one. A `?` can be T. */
  let shows = (path, name, { scope, _ } as part, place) => {
    let member = Typ.project(path_in(part, place), [name]);
    let is_hole = ty => Typ.is_unknown(Typ.head(scope, ty));
    switch (head_at(part, place)) {
    | Some(Unknown(_)) => Open
    | Some(Sig(s)) when !Sig.has_type(Sig.members(Sig.items(s)), name) =>
      Sig.holes(Sig.items(s)).types ? Open : Is_not
    | _ when Option.is_some(Typ.hidden_path(scope, member)) => Is
    | _ =>
      switch (
        Typ.folded_member(scope, path),
        Typ.member_definition(scope, member),
      ) {
      | (_, Some(definition)) when is_hole(definition) => Open
      | (Some(_), Some(definition))
          when
            !speaks_of(own, definition)
            && Typ.equal_up_to_aliases(scope, definition, path) =>
        Is
      | (Some(_) | None, _) => Is_not
      }
    };
  };
  let lost = ref([]);
  /* Whether the type of what is at [place] has what is [below]. More can be known of a
     thing than its type says: `B = (M : {})` is M, and has no member. */
  let has_place = (part, place, below) =>
    List.for_alli(below, ~f=(i, name) =>
      has(name, part, place @ List.take(below, i))
    );
  /* `[·]`, for a thing whose name ends where it is not known which it is. It is that
     at every place. */
  let some_hidden = path =>
    Typ.some_hidden(ctx, ~ended=forget(ctx, ~is_gone=speaks_of(own)), path);
  /* RULE (the page, §6, two ends, and on holes, §4). The first place of a thing in the
     nearest signature that is not a no, as it is called there. Where that only can be
     the thing, it is not known which it is: what is hidden stays so, and is no `?`. */
  let nearest = (around, ~typ=?, ~is, path) =>
    List.find_map(
      around.namers, ~f=({ at: { part, place, _ }, near, _ } as namer) =>
      Sequence.find_map(places_of(namer, path), ~f=((below, choice)) =>
        Option.bind(name_at(around, namer, ~typ?, below), ~f=name =>
          switch (
            has_place(part, place, below)
              ? and_(choice, () => is(part, place @ below)) : Is_not
          ) {
          | Is => Some((near, name))
          | Is_not => None
          | Open =>
            let thing = some_hidden(path);
            Some((
              near,
              Option.value_map(typ, ~default=thing, ~f=name =>
                Typ.project(thing, [name])
              ),
            ));
          }
        )
      )
    );
  let nearer = (whole, (near_part, _) as by_parts) =>
    switch (whole) {
    | Some((near, _) as whole) when near >= near_part => whole
    | Some(_)
    | None => by_parts
    };
  let rec in_type =
          (~found=ref(not_named), around, spot: option(spot), ty: Typ.t)
          : Typ.t =>
    if (!speaks_of(own, thing(ty))) {
      ty;
    } else {
      let ty =
        Typ.map_names(
          ~paths=true,
          ~keep=(name, _) => !speaks_of(own, name),
          ~f=in_type(~found, around, None),
          ty,
        );
      switch (ty.term) {
      | Path(Select(owner, TypeStep, { term: Label(name), _ }))
          when speaks_of(own, thing(owner)) =>
        let owner = thing(owner);
        let owner =
          Typ.needs_owner(owner) || Typ.has_a_gap(owner)
            ? owner : by_first_name(ctx, owner);
        let direct =
          Typ.has_a_gap(owner)
            ? None
            : nearest(around, ~typ=name, ~is=shows(thing(ty), name), owner);
        /* `F(n).T`: what F gives shows it, at a member that is n. */
        let (near, member) =
          nearer(
            direct,
            {
              let (near, owner) = of_path(around, ~takes=None, owner);
              (near, Typ.project(owner, [name]));
            },
          );
        found := Int.max(found^, near);
        if (speaks_of(own, member)) {
          lost := [ty, ...lost^];
        };
        near == not_named ? ty : member;
      | Sig(Closed(items)) =>
        let around = in_signature(ctx, around, spot);
        let of_item = item => {
          let spot =
            switch (spot, Sig.declared_value(item)) {
            | (Some(spot), Some((name, _))) => Some(member_of(spot, name))
            | (Some(_) | None, _) => None
            };
          Sig.map_typ(in_type(~found, around, spot), item);
        };
        {
          ...ty,
          term: Sig(Closed(ClosedSig.map(of_item, items))),
        };
      | Parens(_)
      | Projector(_) => TypWalk.map_parts(in_type(~found, around, spot), ty)
      /* The parts that a thing of this type has: in them it goes on. */
      | Arrow(argument, result) => {
          ...ty,
          term:
            Arrow(
              in_type(~found, around, None, argument),
              in_part(
                ~found,
                around,
                spot,
                result_in,
                Known.result_of,
                result,
              ),
            ),
        }
      | Poly(params, result) => {
          ...ty,
          term:
            Poly(
              params,
              in_part(
                ~found,
                around,
                spot,
                result_in,
                Known.result_of,
                result,
              ),
            ),
        }
      | List(element) => {
          ...ty,
          term:
            List(
              in_part(
                ~found,
                around,
                spot,
                element_in,
                Known.element_of,
                element,
              ),
            ),
        }
      | Prod(entries) =>
        let of_entry = i =>
          in_part(~found, around, spot, entry_in(i), Known.entry(_, i));
        {
          ...ty,
          term:
            Prod(List.mapi(entries, ~f=i => TupleEntry.map(of_entry(i)))),
        };
      /* No thing of another type has a part with a type that is written in it. */
      | _ => TypWalk.map_parts(in_type(~found, around, None), ty)
      };
    }
  and in_part = (~found, around, spot, typ_of_part, known_of_part, ty) =>
    if (!speaks_of(own, thing(ty))) {
      ty;
    } else {
      let spot =
        Option.bind(spot, ~f=part_of(_, typ_of_part, known_of_part));
      in_type(~found, around, spot, ty);
    }
  /* [path] with a member for each part of it that is one of [own] or made from it: the
     first that [takes] holds of, as an argument the first that its function takes. A
     part for which there is none stays. None: only parts of [path] are asked for. */
  and of_path =
      (around, ~takes=Some((_, _) => Is), path: Typ.t): (nearness, Typ.t) => {
    let go = of_path(around);
    /* `P(•) = •`, and so on, and what is made of `[·]` is one that is not known. */
    let rebuilt = (near, ~is_open, step): (nearness, Typ.t) => {
      let made: Typ.t = {
        ...path,
        term: Path(step),
      };
      (
        near,
        is_open ? hole : Typ.has_a_gap(made) ? some_hidden(path) : made,
      );
    };
    if (!speaks_of(own, path)) {
      (not_named, path);
    } else if (Typ.has_a_gap(path)) {
      (anywhere, some_hidden(path));
    } else {
      nearer(
        Option.bind(takes, ~f=is => nearest(around, ~is, path)),
        switch (path.term) {
        /* A member of what has a place itself was looked at already. */
        | Path(Select(p, kind, name)) =>
          let (near, p) = go(~takes=None, p);
          rebuilt(near, ~is_open=Known.is_a_hole(p), Select(p, kind, name));
        | Path(Call(f, x)) =>
          let (near_f, new_f) = go(f);
          /* VALID for this call. A shared tuple needs one name for each
             set of input types, regardless of the routes to it. */
          let seen = ObjectTable.create();
          let equal =
            List.equal(((p, t), (q, u)) =>
              phys_equal(p, q) && phys_equal(t, u)
            );
          let rec argument = (inputs, x: Typ.t) =>
            switch (x.term) {
            | Prod(es) =>
              let names = ObjectTable.find_or_add(seen, x, () => ref([]));
              switch (List.Assoc.find(names^, inputs, ~equal)) {
              | Some(result) => result
              | None =>
                let at_entry = inputs_by_entry(inputs);
                let (near, xs) =
                  List.mapi(es, ~f=(i, e) =>
                    argument(at_entry(i), TupleEntry.value(e))
                  )
                  |> List.unzip;
                let result = (
                  List.fold(near, ~init=not_named, ~f=Int.max),
                  tuple_argument(es, xs),
                );
                names := [(inputs, result), ...names^];
                result;
              };
            /* Only Prod encodes a group of arguments. Every leaf is
               itself a path, so go owns the cases for all path forms. */
            | _ => go(~takes=Some(takes_argument(inputs)), x)
            };
          /* No candidate will be tried for a path that needs no new name. */
          let inputs = speaks_of(own, x) ? inputs_of(around, f) : [];
          let (near_x, x) = argument(inputs, x);
          rebuilt(
            Int.max(near_f, near_x),
            ~is_open=Known.is_a_hole(new_f) || Known.is_a_hole(x),
            Call(new_f, x),
          );
        | Path(Instantiate(p, ty)) =>
          let found = ref(not_named);
          let ty = in_type(~found, around, None, ty);
          let (near, p) = go(p);
          rebuilt(
            Int.max(near, found^),
            ~is_open=Known.is_a_hole(p) || Typ.has_unknown(ty),
            Instantiate(p, ty),
          );
        /* A name that has no place. */
        | _ => (not_named, path)
        },
      );
    };
  };
  let of_whole = (part, ty) =>
    in_type(nothing_around, Some(whole(part)), ty);
  (of_whole, of_path, lost);
};

/* RULE (the page, §6, members). A module that is written out says `m : ρ@m′` of each
   member, and in the types of its members `m′` is always written `ζ.m`. So the name
   that a type has does not depend on what else the module has. [siblings]: the
   names of the members where [ty] is. */
let of_members = (ctx, ~siblings, k: Known.t, ty) => {
  let thing = ty =>
    List.exists(Typ.free_vars(ty), ~f=Ctx.TyVarMap.mem(siblings))
      ? TypWalk.map_roots(
          path =>
            switch (path.term) {
            | Var(x) =>
              switch (Ctx.TyVarMap.find(siblings, x)) {
              | Some(Grammar.ValueRoot(label)) =>
                Option.value(Known.member(k, label).at, ~default=path)
              | Some(TypeRoot(_))
              | None => path
              }
            | _ => path
            },
          ty,
        )
      : ty;
  let closed = Typ.bind_paths(~siblings);
  /* Most types speak of nothing whose name has ended. All that is known of the
     modules in this one is gone through only for those that do. One that no member is
     keeps its hidden name. */
  switch (names(TypWalk.hidden_in(thing(ty)))) {
  | [] => closed(ty)
  | [_, ..._] as own =>
    let (in_type, _, _) = naming(ctx, ~own, ~thing, ());
    closed(in_type(part_in(ctx, closed(ty), k), ty));
  };
};

type lost = {
  path: Typ.t,
  owner: TyVar.t,
};
type ending = {
  typ: Typ.t => (Typ.t, option(lost)),
  known: Known.t,
};

let needed_names = (scope, ty) => {
  let s = Definition.scope(scope);
  Definition.needs(s, Definition.of_typ(s, ty))
  |> List.filter_map(~f=({ what, _ }: Definition.need) =>
       switch (what) {
       | A_name(x) => Some(x)
       | An_unknown(_)
       | Of_nobody => None
       }
     );
};
/* Let a returned member name the parameter where it can. What is
   still needed may refer to the parameter itself. The same binder is
   available in known paths, even when the type needs no such name. */
let result =
    (
      ~argument=?,
      ~leave=Fn.id,
      ~ctx,
      ~inner=ctx,
      ~only_type,
      ~ana,
      ~expected,
      ~typ as typ_of_all,
      k: Known.t,
    )
    : ending => {
  /* The type can name an argument by an exported member. Only that
     question needs its hidden name. In known paths the name is still
     bound, so keep them as they stood at the end of the body. */
  let closed = lazy(leave(k));
  let is_argument = name => Option.exists(argument, ~f=TyVar.equal(name));
  let restore =
    lazy(
      TypWalk.map_roots(path =>
        switch (path.term) {
        | Path(Hidden({ name, _ })) when is_argument(name) =>
          Typ.temp(Var(name))
        /* Only hidden paths naming the function's own argument are restored to its parameter variable. */
        | _ => path
        }
      )
    );
  let from_inside = from_inside(inner, ~ana);
  let own_in = tys =>
    List.concat_map(tys, ~f=TypWalk.hidden_in) |> names |> from_inside;
  let typ = (~left=?, ty) => {
    let own = own_in([ty]);
    if (List.is_empty(own)) {
      (ty, None);
    } else {
      let (in_type, _, lost) = naming(ctx, ~own, ());
      let { scope, _ } as part = part_in(ctx, ty, Lazy.force(closed));
      let ty = in_type(part, ty);
      let needed = needed_names(scope, ty);
      let is_needed = path =>
        names(TypWalk.hidden_in(path))
        |> List.find(~f=x =>
             !is_argument(x)
             && List.mem(own, x, ~equal=TyVar.equal)
             && List.mem(needed, x, ~equal=TyVar.equal)
           )
        |> Option.map(~f=owner =>
             {
               path,
               owner,
             }
           );
      let ty =
        List.exists(needed, ~f=is_argument) ? Lazy.force(restore, ty) : ty;
      (
        forget(~left?, scope, ~is_gone=speaks_of(own), ty),
        List.find_map(List.rev(lost^), ~f=is_needed),
      );
    };
  };
  /* RULE (the page on holes, "Expected `?`"). Where `?` is expected, what speaks of
     these names is `?`, and nothing needs it. An annotation that is left out expects
     nothing, and is no `?`. So is a type of `[·]`: when the hole is filled, there can be
     no member that shows it. */
  let asked = (~is_gone, ty) =>
    Typ.meet(
      ~beside_a_hole=ty => is_gone(ty) ? forget(ctx, ~is_gone, ty) : ty,
      ctx,
      Typ.match_synswitch(expected, ty),
      ty,
    )
    |> Option.value(~default=ty);
  /* A type that is lost is `?`, as it has an error. Where only the type is asked for no
     error is kept, and a recursive function gets that type: so it stays hidden. */
  let hidden = (path: Typ.t) =>
    switch (path.term) {
    | Path(Select(owner, TypeStep, { term: Label(name), _ })) =>
      Typ.project(
        Typ.some_hidden(
          ctx,
          ~ended=forget(ctx, ~is_gone=speaks_of(own_in([owner]))),
          owner,
        ),
        [name],
      )
    /* No other path is a type. */
    | _ => Typ.temp(Unknown(Internal))
    };
  let typ = ty => {
    let is_gone = speaks_of(own_in([ty]));
    let has_a_gap = ty => Typ.has_a_gap(ty);
    switch (typ(ty)) {
    | (_, Some(_)) when Option.is_some(snd(typ(asked(~is_gone, ty)))) =>
      typ(~left=?only_type ? Some(hidden) : None, ty)
    | (ended, _) => (
        !phys_equal(ended, ty) && has_a_gap(ended)
          ? asked(~is_gone=has_a_gap, ended) : ended,
        None,
      )
    };
  };
  /* The same of what is known, by one place for all that are one thing. At that
     place itself it is said how the thing is made, as `F(ζ.K)`, if it is
     ([is_direct]). What has no place is forgotten. */
  let known = {
    let k = Option.is_some(argument) ? k : Lazy.force(closed);
    let own = own_in(Known.paths(k));
    let (_, of_path, _) = naming(ctx, ~own, ());
    let same = Typ.same_path(~same_type=Typ.equal_up_to_aliases(ctx));
    let rec of_part = (~inside=?, ctx, typ, k) => {
      let first_places = (~goes_below=?, ()) =>
        List.map(Known.first_places(~goes_below?, k), ~f=first_named(ctx));
      let things = first_places();
      /* The same rule as [is_direct]: no way goes through what is made or through a
         second name. Where nothing is made, no way matters. */
      let direct =
        if (List.exists(things, ~f=((path, _)) => is_made(path))) {
          let goes_below = it => {
            let (path, place) = first_named(ctx, it);
            !is_made(path)
            && List.find(things, ~f=((p, _)) => same(p, path))
            |> Option.for_all(~f=((_, first)) => same_place(first, place));
          };
          first_places(~goes_below, ());
        } else {
          things;
        };
      let { scope, _ } as part = part_in(~inside?, ctx, typ, k);
      let named_by = (near, things) => {
        near,
        at: whole(part),
        is_this: true,
        things: lazy(things),
        places: Sequence.of_list(things),
      };
      /* A thing of another form is another one, as a number and a module are. */
      let can_be = (place, _, other) =>
        switch (typ_in(part, place), typ_in(part, other)) {
        | (Some(a), Some(b)) =>
          Typ.is_module(scope, a)
          && Typ.is_module(scope, b)
          || Typ.is_consistent(scope, a, b)
            ? Is : Is_not
        | (Some(_) | None, _) => Is
        };
      let by_direct = {
        signatures: 0,
        namers: [named_by(1, direct)],
      };
      let by_any = {
        signatures: 0,
        namers: [named_by(2, direct), named_by(1, things)],
      };
      let self_at = place =>
        Typ.project(~last=ModuleStep, Typ.temp(Path(This)), place);
      let named = (place, path) =>
        snd(of_path(by_any, ~takes=Some(can_be(place)), path));
      /* The places by which things are named. What is said of a part that is on the way
         to one depends on its place, and of no other. */
      let names =
        List.filter_map(things, ~f=((path, place)) =>
          speaks_of(own, path) ? Some(named(place, path)) : None
        );
      let has_a_name = place => {
        let self = self_at(place);
        List.exists(names, ~f=TypWalk.somewhere(Typ.equal(self)));
      };
      let made_of = ObjectTable.create();
      let rec go = (place, { at, parts } as k: Known.t): Known.t => {
        let at' =
          Option.bind(at, ~f=path =>
            if (!speaks_of(own, path)) {
              Some(path);
            } else {
              let path = by_first_name(ctx, path);
              let name = named(place, path);
              let name =
                if (!Typ.equal(name, self_at(place))) {
                  Some(name);
                } else if (List.is_empty(place)) {
                  None;
                } else {
                  Some(snd(of_path(by_direct, ~takes=None, path)));
                };
              Option.filter(name, ~f=name => !speaks_of(own, name));
            }
          );
        let parts' =
          switch (parts) {
          | Nothing => parts
          | Entries(_)
          | Members(_)
          | Result(_)
          | Elements(_) =>
            has_a_name(place)
              ? of_parts(place, parts)
              : ObjectTable.find_or_add(made_of, parts, () =>
                  of_parts(place, parts)
                )
          };
        Option.equal(phys_equal, at, at') && phys_equal(parts, parts')
          ? k
          : {
            at: at',
            parts: parts',
          };
      }
      and of_parts = (place, parts) =>
        switch (parts) {
        | Members(ks) =>
          let ks' =
            List.map(ks, ~f=((name, k)) => (name, go(place @ [name], k)));
          List.for_all2_exn(ks, ks', ~f=((_, k), (_, k')) =>
            phys_equal(k, k')
          )
            ? parts : Known.members(ks').parts;
        | Nothing => parts
        | Entries(_)
        | Result(_)
        | Elements(_) =>
          let k = Known.of_parts(parts);
          if (!List.exists(Known.paths(k), ~f=speaks_of(own))) {
            parts;
          } else {
            Option.value_map(
              typ_in(part, place), ~default=Known.nothing, ~f=ty =>
              own_parts(scope, ty, parts, ~f=(ctx, ty, known_of_part) =>
                of_part(~inside=part, ctx, ty, known_of_part(k))
              )
            ).
              parts;
          };
        };
      go([], k);
    };
    List.is_empty(own) ? k : of_part(ctx, typ_of_all, k);
  };
  {
    typ,
    known,
  };
};
