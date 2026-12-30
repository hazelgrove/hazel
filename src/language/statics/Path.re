open Util.OptUtil.Syntax;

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
let of_literal = (a: Atom.t) => Known.at(Typ.temp(Path(Literal(a))));

let member = (e: Known.t, name) => {
  let it = Known.member(e, name);
  switch (e.at) {
  | Some(this) => {
      ...Typ.resolved(~this, it),
      at: Some(Typ.project(~last=ModuleStep, this, [name])),
    }
  | None => it
  };
};

/* `τ/P` for what a function gives. */
let given = (ctx, fn, path): Known.t => {
  let result = Known.result_of(fn);
  Option.is_some(here(ctx, result))
    ? result
    : {
      ...result,
      at: path,
    };
};
let call = (ctx, fn: Known.t, arg: Known.t) =>
  given(
    ctx,
    fn,
    Option.map2(fn.at, arg.at, ~f=(p, q) => Typ.temp(Path(Call(p, q)))),
  );
let instantiate = (ctx, fn: Known.t, ty) =>
  given(
    ctx,
    fn,
    Option.map(fn.at, ~f=p => Typ.temp(Path(Instantiate(p, ty)))),
  );

let entries_of = (ctx, ty) =>
  switch (Typ.term_of(Typ.head(ctx, ty))) {
  | Prod(entries) => Some(List.map(entries, ~f=TupleEntry.value))
  /* Only tuples have entries. */
  | _ => None
  };

let rec ascribed = (ctx, ty, k: Known.t): Known.t => {
  let parts: Grammar.known_parts(_) =
    switch (k.parts) {
    | Entries(ks) =>
      switch (entries_of(ctx, ty)) {
      | Some(tys) when List.length(tys) == List.length(ks) =>
        Known.entries(List.map2_exn(tys, ks, ~f=ascribed(ctx))).parts
      | Some(_)
      | None => Nothing
      }
    | Members(_) when !Typ.hides_members(ctx, ty) => k.parts
    /* A written type says nothing of what a function gives (§5). */
    | Members(_)
    | Result(_)
    | Elements(_)
    | Nothing => Nothing
    };
  {
    at:
      Typ.hides_members(ctx, ty)
        ? None : Option.map(k.at, ~f=p => Typ.value_view(ctx, p, ty)),
    parts,
  };
};

let exported = (ctx, entries: list((string, Ctx.var_entry))) =>
  List.map(
    entries,
    ~f=((label, entry)) => {
      let known =
        Option.is_none(entry.known.at) && Typ.is_module(ctx, entry.typ)
          ? of_var(entry) : entry.known;
      (label, Typ.resolved(~this=Typ.temp(Var(entry.name)), known));
    },
  );

/* Which part of a module: the names of the members on the way to it. */
type place = list(string);
let compare_places = (a, b) =>
  switch (Int.compare(List.length(a), List.length(b))) {
  | 0 => List.compare(String.compare, a, b)
  | shorter => shorter
  };

/* The modules in a thing, each by its first name, with the places where it is. */
let places = (ctx, k: Known.t): list((Typ.t, place)) => {
  let rec go = (way, k: Known.t) =>
    Option.to_list(
      Option.map(k.at, ~f=p => (by_first_name(ctx, p), List.rev(way))),
    )
    @ (
      switch (k.parts) {
      | Members(ks) =>
        List.concat_map(ks, ~f=((name, k)) => go([name, ...way], k))
      /* No path leads to a part of these. */
      | Nothing
      | Entries(_)
      | Result(_)
      | Elements(_) => []
      }
    );
  go([], k)
  |> List.stable_sort(~compare=((_, a), (_, b)) => compare_places(a, b));
};

let names = List.map(~f=(it: Grammar.hidden(_)) => it.name);
let speaks_of = (own, ty) =>
  List.exists(TypWalk.hidden_in(ty), ~f=(it: Grammar.hidden(_)) =>
    List.mem(own, it.name, ~equal=TyVar.equal)
  );

/* The places of a thing: where it is itself, or a member of what is there. */
let rec places_of = (ctx, ~places, path: Typ.t): list(place) => {
  let same = Typ.same_path(~same_type=Typ.equal_up_to_aliases(ctx));
  let here =
    List.filter_map(places, ~f=((p, place)) =>
      Option.some_if(same(p, path), place)
    );
  switch (path.term) {
  | Path(Select(p, ModuleStep, { term: Label(name), _ })) =>
    List.map(places_of(ctx, ~places, p), ~f=place => place @ [name])
    |> List.append(here)
    |> List.stable_sort(~compare=compare_places)
  /* No other step leads to a member. */
  | _ => here
  };
};

/* [path] with a place for each part of it that is one of [own] or made from it: the
   first that [takes] holds of, as an argument the first that its function takes.
   [at]: a place as a path. None if a part has no such place. */
let rec at_places =
        (
          ctx,
          ~own,
          ~places,
          ~takes_argument,
          ~takes=_ => true,
          ~at,
          ~in_type,
          path: Typ.t,
        )
        : option(Typ.t) => {
  let go = at_places(ctx, ~own, ~places, ~takes_argument, ~at, ~in_type);
  let rebuilt = (step): Typ.t => {
    ...path,
    term: Path(step),
  };
  if (!speaks_of(own, path)) {
    Some(path);
  } else {
    let found =
      places_of(ctx, ~places, path)
      |> List.filter(~f=takes)
      |> List.find_map(~f=at);
    switch (found, path.term) {
    | (Some(_), _) => found
    /* A member of what has a place itself was looked at already. */
    | (None, Path(Select(p, kind, name))) =>
      Option.map(go(~takes=_ => false, p), ~f=p =>
        rebuilt(Select(p, kind, name))
      )
    | (None, Path(Call(f, x))) =>
      Option.map2(go(f), go(~takes=takes_argument(f), x), ~f=(f, x) =>
        rebuilt(Call(f, x))
      )
    | (None, Path(Instantiate(p, ty))) =>
      let ty = in_type(ty);
      speaks_of(own, ty)
        ? None : Option.map(go(p), ~f=p => rebuilt(Instantiate(p, ty)));
    /* A name that has no place. */
    | (None, _) => None
    };
  };
};

/* Where a type stands: in signatures, the innermost first, each with its place in
   the result if it is the type of a part of that; and whether outside of these is
   what is known of the result. */
type around = {
  signatures: list(option(place)),
  is_known: bool,
};

let rec after = (prefix: place, place: place) =>
  switch (prefix, place) {
  | ([], rest) => Some(rest)
  | ([x, ...prefix], [y, ...place]) when String.equal(x, y) =>
    after(prefix, place)
  | ([_, ..._], _) => None
  };

/* The member at [place], or its type T: as the signatures around name it, `ζ′.K`
   inside of the one that stands at the front of its place, or from [This]. */
let named_within = ({ signatures, is_known }: around, ~typ=?, place) => {
  let owner_and_type = owner =>
    switch (typ) {
    | Some(name) => Typ.project(owner, [name])
    | None => owner
    };
  let in_signature =
    List.find_mapi(signatures, ~f=(up, at) =>
      switch (typ, Option.bind(at, ~f=at => after(at, place))) {
      | (_, Some([first, ...rest])) =>
        let member =
          Typ.temp(
            TypeMember({
              up,
              root: ValueRoot(first),
            }),
          );
        Some(owner_and_type(Typ.project(~last=ModuleStep, member, rest)));
      | (Some(name), Some([])) =>
        Some(
          Typ.temp(
            TypeMember({
              up,
              root: TypeRoot(name),
            }),
          ),
        )
      /* The module of a signature has no name in it. */
      | (None, Some([]))
      | (_, None) => None
      }
    );
  let from_this = () =>
    Option.some_if(
      is_known,
      owner_and_type(
        Typ.project(~last=ModuleStep, Typ.temp(Path(This)), place),
      ),
    );
  Option.first_some(in_signature, from_this());
};

let outside_of = (ctx: Ctx.t, tys) => {
  let of_entry = (entry: Ctx.entry) =>
    switch (entry) {
    | VarEntry({ typ, known, _ }) => [typ, ...Known.paths(known)]
    | TVarEntry({ kind: Singleton(ty), _ }) => [ty]
    | TVarEntry({ kind: Abstract | Called(_), _ })
    | ConstructorEntry(_)
    | TheoremEntry(_)
    | LivelitEntry(_) => []
    };
  tys
  @ List.concat_map(Ctx.type_scope(ctx), ~f=of_entry)
  |> List.concat_map(~f=TypWalk.hidden_in)
  |> TypWalk.with_entries
  |> names;
};

/* Those of these names that neither the scope nor the expected type speaks of: they
   are from inside, as a type has its names from these or from what is hidden there. */
let from_inside = (ctx, ~ana) => {
  let outside = lazy(outside_of(ctx, [ana]));
  List.filter(~f=x => !List.mem(Lazy.force(outside), x, ~equal=TyVar.equal));
};

/* RULE (the page, §6). What two things know of their parts, joined, where [typ] is
   what their types are joined to. A path that both have at one place is kept, if
   the two are joined ([Typ.join_paths]). And two members are one thing in the
   whole if they are in both, whatever name each has for it: read at one self, a
   member is known by the first one that it is the same as in both.

   A tuple's entries, a result and an element know only of themselves. */
let rec join_two =
        (~joining: Typ.joining, ctx, typ, a: Known.t, b: Known.t): Known.t => {
  let below = join_two(~joining, ctx);
  let joined = (ctx, p, q) =>
    switch (Compare.paths(~of_branches=joining.of_branches, ctx, p, q)) {
    | Yes =>
      let part = (t, u) =>
        Typ.meet(~joining, ctx, t, u) |> Option.value(~default=t);
      Some(Typ.join_paths(~part, ~joining, ctx, p, q));
    | No
    | Stopped => None
    };
  let whole = Option.join(Option.map2(a.at, b.at, ~f=joined(ctx)));
  let head = lazy(Typ.term_of(Typ.head(ctx, typ)));
  let parts: Grammar.known_parts(_) =
    switch (a.parts, b.parts) {
    | (Entries(xs), Entries(ys)) =>
      switch (entries_of(ctx, typ)) {
      | Some(tys)
          when
            List.length(tys) == List.length(xs)
            && List.length(tys) == List.length(ys) =>
        Known.entries(
          List.map2_exn(tys, List.zip_exn(xs, ys), ~f=(ty, (x, y)) =>
            below(ty, x, y)
          ),
        ).
          parts
      | Some(_)
      | None => Nothing
      }
    | (Result(x), Result(y)) =>
      switch (Lazy.force(head)) {
      | Arrow(_, ty)
      | Poly(_, ty) => Known.result(below(ty, x, y)).parts
      /* No other type is a function's. */
      | _ => Nothing
      }
    | (Elements(x), Elements(y)) =>
      switch (Lazy.force(head)) {
      | List(ty) => Known.elements(below(ty, x, y)).parts
      /* No other type has elements. */
      | _ => Nothing
      }
    | (Members(_), Members(_) | Nothing)
    | (Nothing, Members(_)) =>
      join_members(~joining, ~joined, ctx, typ, a, b)
    | (Nothing | Entries(_) | Members(_) | Result(_) | Elements(_), _) =>
      Nothing
    };
  {
    at: whole,
    parts,
  };
}
and join_members = (~joining, ~joined, ctx, typ, a, b) => {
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
  let (whole_a, whole_b) = {
    let at_self = Typ.resolved(~this=at([]));
    (at_self(a), at_self(b));
  };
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
    /* No path leads to a part of these. */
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
    places_in([], whole_a)
    @ places_in([], whole_b)
    @ mentioned(whole_a)
    @ mentioned(whole_b)
    |> List.dedup_and_sort(~compare=compare_places)
    |> List.filter(~f=place => !List.is_empty(place))
    |> List.map(~f=place =>
         (place, thing(whole_a, place), thing(whole_b, place))
       );
  let is_one = (p, q) =>
    Typ.fast_equal(p, q)
    || (
      switch (Compare.paths(ctx, p, q)) {
      | Yes => true
      | No
      | Stopped => false
      }
    );
  let is_of_self = path =>
    List.mem(Typ.free_vars(path), self, ~equal=TyVar.equal);
  let rec path = (p: Typ.t, q: Typ.t): option(Typ.t) => {
    let first =
      List.find_map(things, ~f=((place, p', q')) =>
        Option.some_if(is_one(p, p') && is_one(q, q'), at(place))
      );
    let made = (step): Typ.t => Typ.temp(Path(step));
    switch (is_of_self(p) || is_of_self(q), first, p.term, q.term) {
    | (false, _, _, _) =>
      switch (joined(ctx, p, q)) {
      | Some(path) => Some(path)
      | None => first
      }
    | (true, Some(_), _, _) => first
    | (true, None, Path(Call(f, x)), Path(Call(g, y))) =>
      Option.map2(path(f, g), path(x, y), ~f=(f, x) => made(Call(f, x)))
    | (
        true,
        None,
        Path(Select(p, kind, { term: Label(l), _ } as name)),
        Path(Select(q, _, { term: Label(r), _ })),
      )
        when String.equal(l, r) =>
      Option.map(path(p, q), ~f=p => made(Select(p, kind, name)))
    | (true, None, _, _) => Option.some_if(is_one(p, q), p)
    };
  };
  /* [implied]: what the path of the thing around says of it already. */
  let rec go = (way, implied, a: Known.t, b: Known.t): Known.t => {
    let place = List.rev(way);
    let found =
      List.is_empty(place)
        ? None : path(thing(whole_a, place), thing(whole_b, place));
    /* Its own place says nothing of it: that comes first where the two are not one,
       as `P.s` is for `P : {let s = 0}` and `P : {let s : Int}`. */
    let at =
      Option.filter(found, ~f=path =>
        !Typ.equal(path, implied) && !Typ.equal(path, at(place))
      );
    let implied = Option.value(at, ~default=implied);
    let names = (k: Known.t) =>
      switch (k.parts) {
      | Members(ks) => List.map(ks, ~f=fst)
      | Nothing
      | Entries(_)
      | Result(_)
      | Elements(_) => []
      };
    let parts =
      switch (a.parts, b.parts) {
      | (Members(_), Members(_) | Nothing)
      | (Nothing, Members(_)) =>
        names(a)
        @ List.filter(names(b), ~f=name =>
            !List.mem(names(a), name, ~equal=String.equal)
          )
        |> List.map(~f=name =>
             (
               name,
               go(
                 [name, ...way],
                 project(implied, [name]),
                 Known.member(a, name),
                 Known.member(b, name),
               ),
             )
           )
        |> Known.members
      | (Nothing | Entries(_) | Members(_) | Result(_) | Elements(_), _) =>
        switch (
          Typ.path_value_type(ctx, project(Typ.temp(Var(self)), place))
        ) {
        | Some(typ) =>
          join_two(
            ~joining,
            ctx,
            typ,
            {
              at: None,
              parts: a.parts,
            },
            {
              at: None,
              parts: b.parts,
            },
          )
        | None => Known.nothing
        }
      };
    {
      at,
      parts: parts.parts,
    };
  };
  relative(~this=self, go([], at([]), whole_a, whole_b)).parts;
};

/* No two things of one branch are joined, and a name `z` for two is the same
   wherever they come together, also in what is known. */
let branches = (ctx, ~ana, es: list((Typ.t, Known.t))): Typ.joining => {
  let hidden =
    List.concat_map(es, ~f=((ty, k)) => [ty, ...Known.paths(k)])
    |> List.concat_map(~f=TypWalk.hidden_in)
    |> TypWalk.with_entries
    |> names
    |> from_inside(ctx, ~ana);
  let of_branches = List.mem(hidden, ~equal=TyVar.equal);
  Typ.joining(ctx, ~of_branches, ~known=join_two);
};
/* The things of a list are no branches: each is what it is alone. */
let no_branches: Typ.joining = {
  of_branches: _ => false,
  of_two: (h, _) => h,
};

let common = (~joining=no_branches, ctx, typ, ks: list(Known.t)) =>
  List.reduce(ks, ~f=(acc, k) => join_two(~joining, ctx, typ, k, acc))
  |> Option.value(~default=Known.nothing);

/* RULE (the page, §6, members). A thing with a name `h` that has ended, and that is
   at a place that has a name now, `x`, `x.m` or a member of a module that ends, is
   called by that. `h` goes, if nothing that stays speaks of it: no type of these
   things or around them, and nothing that is known of what has no such place, nor
   an entry of one of these. Of the first thing at a place nothing is said then. */
let called_by_places = (ctx, ~at, tys, k: Known.t): Known.t => {
  let all = Known.paths(k);
  let at_places =
    lazy(
      List.filter_map(
        places(ctx, k),
        ~f=((path, place)) => {
          let+ h =
            switch (path.term) {
            | Path(Hidden({ name, _ })) => Some(name)
            | _ => None
            };
          (h, at(place));
        },
      )
    );
  let has_place = (it: Grammar.hidden(_)) =>
    List.Assoc.mem(Lazy.force(at_places), it.name, ~equal=TyVar.equal);
  let hidden = List.concat_map(all, ~f=TypWalk.hidden_in);
  if (!List.exists(hidden, ~f=has_place)) {
    k;
  } else {
    let stay =
      names(
        TypWalk.with_entries(List.filter(hidden, ~f=h => !has_place(h))),
      )
      @ outside_of(ctx, tys);
    let place_of = x =>
      List.mem(stay, x, ~equal=TyVar.equal)
        ? None
        : List.Assoc.find(Lazy.force(at_places), x, ~equal=TyVar.equal);
    let called =
      TypWalk.map_roots(path =>
        switch (path.term) {
        | Path(Hidden({ name, _ })) =>
          Option.value(place_of(name), ~default=path)
        | _ => path
        }
      );
    let rec go = (way, k: Known.t): Known.t => {
      let place = List.rev(way);
      let at =
        Option.map(k.at, ~f=path => called(by_first_name(ctx, path)))
        |> Option.filter(~f=path => !Typ.equal(path, at(place)));
      let parts =
        switch (k.parts) {
        | Members(ks) =>
          Known.members(
            List.map(ks, ~f=((name, k)) => (name, go([name, ...way], k))),
          ).
            parts
        | (Nothing | Entries(_) | Result(_) | Elements(_)) as parts => parts
        };
      {
        at,
        parts,
      };
    };
    go([], k);
  };
};

let of_members = (ctx, ty) =>
  called_by_places(
    ctx,
    ~at=Typ.project(~last=ModuleStep, Typ.temp(Path(This))),
    [ty],
  );

let bind = (~ctx, ~scope, names) => {
  let names =
    List.filter_map(names, ~f=((x, k)) =>
      Option.map(Ctx.lookup_var_named(scope, x), ~f=entry =>
        (entry, Known.map(k, ~f=path => Some(by_first_name(ctx, path))))
      )
    );
  /* One after the other they have a name each, as members have. */
  let number = Printf.sprintf("%06d");
  let entry_at = i => fst(List.nth_exn(names, Int.of_string(i)));
  let at = place =>
    switch (place) {
    | [i, ...rest] =>
      Typ.project(~last=ModuleStep, Typ.temp(Var(entry_at(i).name)), rest)
    | [] => Typ.temp(Path(This))
    };
  let k =
    Known.members(List.mapi(names, ~f=(i, (_, k)) => (number(i), k)))
    |> called_by_places(
         ctx,
         ~at,
         List.map(names, ~f=((entry: Ctx.var_entry, _)) => entry.typ),
       );
  List.foldi(
    names,
    ~init=Ctx.TyVarMap.empty,
    ~f=(i, map, ({ name, _ }: Ctx.var_entry, _)) => {
      let k = relative(~this=name, Known.member(k, number(i)));
      Known.is_nothing(k) ? map : Ctx.TyVarMap.set(map, ~key=name, ~data=k);
    },
  );
};

/* `·`: a type of what is gone, where nothing asks for it. */
let rec forget = (ctx, own, ty: Typ.t): Typ.t => {
  let go = forget(ctx, own);
  if (!speaks_of(own, ty)) {
    ty;
  } else {
    switch (Typ.head_and_args(ty)) {
    | ({ term: Path(_), _ } as path, _) when speaks_of(own, path) =>
      Typ.temp(Unknown(Internal))
    /* What is made of it can have a head that has nothing of it. */
    | (_, [_, ..._])
    | ({ term: ProdExtension(_) | ProdProjection(_), _ }, []) =>
      let head = Typ.folded_head(ctx, ty);
      Typ.fast_equal(head, ty) ? TypWalk.map_parts(go, ty) : go(head);
    | (_, []) => TypWalk.map_parts(go, ty)
    };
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

let result = (~ctx, ~ana, ~typ as whole, k: Known.t): ending => {
  let from_inside = from_inside(ctx, ~ana);
  let own_in = tys =>
    List.concat_map(tys, ~f=TypWalk.hidden_in) |> names |> from_inside;
  let places = lazy(places(ctx, k));
  let self = TyVar.at("", PathRoot(Id.invalid));
  /* The result by a name, and what holds of its members. */
  let with_result = ty => {
    let scope =
      Ctx.extend(
        ctx,
        VarEntry({
          name: self,
          id: Id.invalid,
          typ: ty,
          custom_statics: None,
          known: k,
        }),
      );
    let at = place =>
      Typ.project(~last=ModuleStep, Typ.temp(Var(self)), place);
    (scope, at);
  };
  /* A type and a path with a member of the result for each of [own] in it, and the
     types where one has none. */
  let naming = (~own, ty) => {
    let (scope, at) = with_result(ty);
    let places = Lazy.force(places);
    let takes_argument = (fn, place) =>
      switch (
        Option.map(Typ.path_value_type(scope, fn), ~f=ty =>
          Typ.term_of(Typ.head(scope, ty))
        ),
        Typ.path_value_type(scope, at(place)),
      ) {
      | (Some(Arrow(expected, _)), Some(given)) =>
        Compare.fits(
          ~seal=false,
          ~holes=Sig.no_holes,
          scope,
          Known.at(at(place)),
          given,
          expected,
        )
        |> Compare.does_fit
      /* What is no function, or no thing, is an error of its own. */
      | _ => true
      };
    /* `σ′@ζ.K` shows T if T is abstract in `σ′`. One that comes back to itself
       through its module is a definition, and is shown by the same one. */
    let shows = (path, name, place) => {
      let member = Typ.project(at(place), [name]);
      Option.is_some(Typ.hidden_path(scope, member))
      || (
        switch (
          Typ.folded_member(scope, path),
          Typ.member_definition(scope, member),
        ) {
        | (Some(_), Some(definition)) =>
          !speaks_of(own, definition)
          && Typ.equal_up_to_aliases(scope, definition, path)
        | (Some(_) | None, _) => false
        }
      );
    };
    let lost = ref([]);
    let rec in_type = (around, place: option(place), ty: Typ.t): Typ.t =>
      if (!speaks_of(own, ty)) {
        ty;
      } else {
        let ty =
          Typ.map_names(
            ~paths=true,
            ~keep=(name, _) => !speaks_of(own, name),
            ~f=in_type(around, None),
            ty,
          );
        switch (ty.term) {
        | Path(Select(owner, TypeStep, { term: Label(name), _ }))
            when speaks_of(own, owner) =>
          let owner =
            Typ.needs_owner(owner) ? owner : by_first_name(ctx, owner);
          let direct =
            places_of(ctx, ~places, owner)
            |> List.filter(~f=shows(ty, name))
            |> List.find_map(~f=named_within(around, ~typ=name));
          /* `F(n).T`: what F gives shows it, at a member that is n. */
          let made = () =>
            of_path(around, ~takes=_ => false, owner)
            |> Option.map(~f=owner => Typ.project(owner, [name]));
          switch (Option.first_some(direct, made())) {
          | Some(member) => member
          | None =>
            lost := [ty, ...lost^];
            ty;
          };
        | Sig(Closed(items)) =>
          let around = {
            ...around,
            signatures: [place, ...around.signatures],
          };
          let of_item = item => {
            let place =
              switch (place, Sig.declared_value(item)) {
              | (Some(place), Some((name, _))) => Some(place @ [name])
              | (Some(_) | None, _) => None
              };
            Sig.map_typ(in_type(around, place), item);
          };
          {
            ...ty,
            term: Sig(Closed(ClosedSig.map(of_item, items))),
          };
        | Parens(_)
        | Projector(_) => TypWalk.map_parts(in_type(around, place), ty)
        | _ => TypWalk.map_parts(in_type(around, None), ty)
        };
      }
    and of_path = (around, ~takes=?, path) =>
      at_places(
        ctx,
        ~own,
        ~places,
        ~takes_argument,
        ~takes?,
        ~at=named_within(around),
        ~in_type=in_type(around, None),
        path,
      );
    (scope, in_type, of_path, lost);
  };
  let typ = ty => {
    let own = own_in([ty]);
    if (List.is_empty(own)) {
      (ty, None);
    } else {
      let (scope, in_type, _, lost) = naming(~own, ty);
      let nowhere = {
        signatures: [],
        is_known: false,
      };
      let ty = in_type(nowhere, Some([]), ty);
      let needed = {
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
      let is_needed = path =>
        names(TypWalk.hidden_in(path))
        |> List.find(~f=x =>
             List.mem(own, x, ~equal=TyVar.equal)
             && List.mem(needed, x, ~equal=TyVar.equal)
           )
        |> Option.map(~f=owner =>
             {
               path,
               owner,
             }
           );
      (
        forget(scope, own, ty),
        List.find_map(List.rev(lost^), ~f=is_needed),
      );
    };
  };
  /* The same of what is known, where the first place of a thing says nothing of
     itself. What has no place is forgotten. */
  let known = {
    let own = own_in(Known.paths(k));
    if (List.is_empty(own)) {
      k;
    } else {
      let (_, _, of_path, _) = naming(~own, whole);
      let from_this = {
        signatures: [],
        is_known: true,
      };
      let rec go = (way, k: Known.t): Known.t => {
        let here = named_within(from_this, List.rev(way));
        let at =
          Option.bind(k.at, ~f=path =>
            speaks_of(own, path)
              ? of_path(from_this, by_first_name(ctx, path))
                |> Option.filter(~f=path =>
                     !Option.exists(here, ~f=Typ.equal(path))
                   )
              : Some(path)
          );
        let parts =
          switch (k.parts) {
          | Members(ks) =>
            Known.members(
              List.map(ks, ~f=((name, k)) =>
                (name, go([name, ...way], k))
              ),
            ).
              parts
          | Nothing
          | Entries(_)
          | Result(_)
          | Elements(_) =>
            /* No place is in what is a [This] of its own. */
            Known.map(
              ~f=path => Option.some_if(!speaks_of(own, path), path),
              {
                at: None,
                parts: k.parts,
              },
            ).
              parts
          };
        {
          at,
          parts,
        };
      };
      go([], k);
    };
  };
  {
    typ,
    known,
  };
};
