/* A type is as deep as a program writes it. A walk over one that goes in steps
   (Trampoline) has nothing on the stack for a type that waits for its parts, so it
   goes through a type of any depth. */
open Alcotest;
open Language;

let t = (term: Typ.term): Typ.t => Typ.temp(term);
let int_ty = t(Atom(Int));

/* One more level around a type, and what is in one. */
type level = {
  around: Typ.t => Typ.t,
  inside: Typ.t => option(Typ.t),
};
let a = TyVar.of_written("A");
let f = TyVar.of_written("F");
let levels = [
  (
    "arrows to the right",
    {
      around: ty => t(Arrow(int_ty, ty)),
      inside: ty =>
        switch (Typ.written_term(ty)) {
        | Arrow(_, ty) => Some(ty)
        | _ => None
        },
    },
  ),
  (
    "arrows to the left",
    {
      around: ty => t(Arrow(ty, int_ty)),
      inside: ty =>
        switch (Typ.written_term(ty)) {
        | Arrow(ty, _) => Some(ty)
        | _ => None
        },
    },
  ),
  (
    "tuples",
    {
      around: ty => t(Prod([Unlabeled(int_ty), Unlabeled(ty)])),
      inside: ty =>
        switch (Typ.written_term(ty)) {
        | Prod([_, Unlabeled(ty)]) => Some(ty)
        | _ => None
        },
    },
  ),
  (
    "sums",
    {
      around: ty =>
        t(Sum([Variant("A", ConstructorMap.empty_variant_ann, Some(ty))])),
      inside: ty =>
        switch (Typ.written_term(ty)) {
        | Sum([Variant(_, _, ty)]) => ty
        | _ => None
        },
    },
  ),
  (
    "brackets with arrows between",
    {
      around: ty => t(List(t(Arrow(int_ty, ty)))),
      inside: ty =>
        switch (Typ.written_term(ty)) {
        | List(inner) =>
          switch (Typ.written_term(inner)) {
          | Arrow(_, ty) => Some(ty)
          | _ => None
          }
        | _ => None
        },
    },
  ),
  (
    "applications",
    {
      around: ty => t(TypParamAp(t(Var(f)), ty)),
      inside: ty =>
        switch (Typ.written_term(ty)) {
        | List(ty)
        | TypParamAp(_, ty) => Some(ty)
        | _ => None
        },
    },
  ),
];

let rec depth_and_leaf = (~depth=0, { inside, _ } as level, ty) =>
  switch (inside(ty)) {
  | Some(ty) => depth_and_leaf(~depth=depth + 1, level, ty)
  | None => (depth, ty)
  };
let ctx = {
  let abs = t(TypAbs(Var(a) |> TPat.temp, t(List(t(Var(a))))));
  let ctx = Ctx.extend_alias(Ctx.empty, a, Id.invalid, int_ty);
  Ctx.extend_alias(ctx, f, Id.invalid, abs);
};
/* What other walks keep of each part is found while there is none around it. */
let read = ty => {
  ignore(Part.of_typ(ty));
  ignore(Typ.free_vars(ty));
  ignore(TypHash.hash(ty));
  ty;
};
/* More than the 60 MB of stack that the tests have (run_node.sh) hold for a walk with
   some frames for each level. Fewer would find nothing, so these are full tests. */
let n = 30_000;

/* PROPERTY. A walk in steps goes through a type of any depth: what it makes of [n]
   levels around a leaf has [n] levels, and what it makes of the leaf inside. */
let goes_to_the_leaf = (level, walk, ty, leaf) => {
  let (depth, found) = depth_and_leaf(level, walk(ty));
  check(int, "levels", n, depth);
  check(bool, "the leaf", true, Typ.equal(found, leaf));
};

let tests = (
  "Deep types",
  List.concat_map(
    levels,
    ~f=((name, level)) => {
      let nested = around => Fn.apply_n_times(~n, around, t(Var(a)));
      let goes_to_the_leaf = goes_to_the_leaf(level);
      [
        test_case("written out: " ++ name, `Slow, () =>
          goes_to_the_leaf(
            Typ.normalize(ctx),
            nested(ty => read(level.around(ty))),
            int_ty,
          )
        ),
        test_case("resolved: " ++ name, `Slow, () =>
          goes_to_the_leaf(
            Typ.resolve_vars(ctx),
            nested(level.around),
            t(Var(a)),
          )
        ),
      ];
    },
  ),
);
