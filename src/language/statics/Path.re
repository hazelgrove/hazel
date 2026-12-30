let is_bound = (ctx, path) =>
  List.for_all(Typ.free_vars(path), ~f=Typ.is_bound(ctx));
let here = (ctx, { at, _ }: Known.t) =>
  Option.filter(at, ~f=is_bound(ctx));

let of_var = ({ name, known, _ }: Ctx.var_entry): Known.t => {
  ...known,
  at: Some(Typ.temp(Var(name))),
};
let of_literal = (a: Atom.t) => Known.at(Typ.temp(Path(Literal(a))));

let member = (e: Known.t, name) => {
  let it = Known.member(e, name);
  switch (e.at) {
  | Some(p) => {
      ...it,
      at: Some(Typ.project(~last=ModuleStep, p, [name])),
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
  let parts: Known.parts =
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

let same = (ctx, p, q) =>
  Typ.same_path(
    ~same_type=Typ.equal_up_to_aliases(ctx),
    Typ.canonical_path(ctx, p),
    Typ.canonical_path(ctx, q),
  );
let common = (ctx, ks) =>
  List.reduce(ks, ~f=Known.common(~same=same(ctx)))
  |> Option.value(~default=Known.nothing);

/* A path by its first names, with the way it was written for whoever reads it
   back outside. */
let by_first_names = (ctx, written: Typ.t) => {
  let path = Typ.canonical_path(ctx, written);
  switch (written.term) {
  | Path(Call(_) | Instantiate(_) | Narrow(_))
      when !phys_equal(written, path) =>
    IdTagged.with_called(
      [
        {
          name: written,
          args: [],
        },
      ],
      path,
    )
  | _ => path
  };
};

/* [f] of each path to a type of a module that is in [ty]. */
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

let leave = (~inner, ~outer, k) => {
  /* A type in a path can end where the path does not, as D in
     `type D = Desk in f((Big : D))`. */
  let close = TypWalk.map_path_types(Typ.leave_scope(~inner, ~outer));
  Known.map(
    k,
    ~f=path => {
      let path = is_bound(outer, path) ? path : close(path);
      let spelled = lazy(Typ.spelled_path(~at=outer, inner, path));
      Some(
        if (is_bound(outer, path)) {
          path;
        } else if (is_bound(outer, Lazy.force(spelled))) {
          Lazy.force(spelled);
        } else {
          Typ.canonical_path(inner, path)
          |> TypWalk.map_path_types(in_types(Typ.canonical_path(inner)));
        },
      );
    },
  );
};
let leave_many = (~inner, ~outer, k) =>
  Known.map(leave(~inner, ~outer, k), ~f=path =>
    Option.some_if(is_bound(outer, path), path)
  );

let exported = (ctx, entries: list((string, Ctx.var_entry))) =>
  List.map(entries, ~f=((label, entry)) =>
    (
      label,
      Option.is_none(entry.known.at) && Typ.is_module(ctx, entry.typ)
        ? of_var(entry) : entry.known,
    )
  );

/* Owners before what is made from them. Aliases can share both operands of a
   call. The depth depends on the path alone. */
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

let bind = (~ctx, ~scope, names) => {
  let member_at = (place, name) =>
    Option.map(place, ~f=p => Typ.project(~last=ModuleStep, p, [name]));
  /* The paths to things out of scope, and the places that these are at. */
  let rec lost = (place, k: Known.t) => {
    let here =
      switch (k.at, place) {
      | (Some(path), Some(place)) when !is_bound(ctx, path) => [
          (path, place),
        ]
      | (Some(_) | None, _) => []
      };
    let parts =
      switch (k.parts) {
      | Members(ks) =>
        List.concat_map(ks, ~f=((name, k)) =>
          lost(member_at(place, name), k)
        )
      /* No path leads to a part of these. */
      | Nothing
      | Entries(_)
      | Result(_)
      | Elements(_) => []
      };
    here @ parts;
  };
  let same_path = Typ.same_path(~same_type=Typ.equal_up_to_aliases(scope));
  let from = (owners, path) => {
    let find = p => List.Assoc.find(owners, p, ~equal=same_path);
    let in_type =
      in_types(ty => Option.value(Typ.rebase(~find, ty), ~default=ty));
    Option.value(Typ.rebase(~find, ~in_type, path), ~default=path);
  };
  let names =
    List.filter_map(names, ~f=((x, k)) =>
      Ctx.lookup_var_named(scope, x)
      |> Option.map(~f=({ name, _ }: Ctx.var_entry) => (name, k))
    );
  let owners =
    List.concat_map(names, ~f=((x, k)) =>
      lost(Some(Typ.temp(Var(x))), k)
    )
    |> List.stable_sort(~compare=((a, _), (b, _)) =>
         Int.compare(depth(a), depth(b))
       )
    |> List.fold(~init=[], ~f=(owners, (path, place)) =>
         is_bound(scope, from(owners, path))
           ? owners : [(path, place), ...owners]
       );
  let rec named = (place, k: Known.t): Known.t => {
    let at =
      Option.bind(
        k.at,
        ~f=path => {
          let path =
            is_bound(ctx, path)
              ? by_first_names(ctx, path) : from(owners, path);
          Option.some_if(!Option.exists(place, ~f=Typ.equal(path)), path);
        },
      );
    let parts: Known.parts =
      switch (k.parts) {
      | Members(ks) =>
        Members(
          List.map(ks, ~f=((name, k)) =>
            (name, named(member_at(place, name), k))
          ),
        )
      | Entries(ks) => Entries(List.map(ks, ~f=named(None)))
      | Result(k) => Result(named(None, k))
      | Elements(k) => Elements(named(None, k))
      | Nothing => Nothing
      };
    {
      at,
      parts,
    };
  };
  List.fold(
    names,
    ~init=Ctx.TyVarMap.empty,
    ~f=(map, (x, k)) => {
      let k = named(Some(Typ.temp(Var(x))), k);
      Known.is_nothing(k) ? map : Ctx.TyVarMap.set(map, ~key=x, ~data=k);
    },
  );
};

let places_in = (ctx, ~up, k: Known.t) => {
  let rec go = (place, k: Known.t) =>
    switch (k.parts) {
    | Members(ks) =>
      List.concat_map(
        ks,
        ~f=((name, k)) => {
          let here = place(name);
          let own =
            Option.map(k.at, ~f=p => (Typ.canonical_path(ctx, p), here));
          Option.to_list(own)
          @ go(name => Typ.project(~last=ModuleStep, here, [name]), k);
        },
      )
    /* No path leads to a part of these. */
    | Nothing
    | Entries(_)
    | Result(_)
    | Elements(_) => []
    };
  go(
    name =>
      Typ.temp(
        TypeMember({
          up,
          root: ValueRoot(name),
        }),
      ),
    k,
  );
};
