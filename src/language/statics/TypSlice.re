/* Type slices: gapped types keyed by their structure for memo lookup. */

type t = {
  ty: Typ.t,
  key: string,
};

let digests: ObjectTable.t(Typ.t, string) = ObjectTable.create();

let rec digest = (ty: Typ.t): string =>
  switch (Typ.term_of(ty)) {
  | Parens(inner)
  | Projector(_, inner) => digest(inner)
  | term => ObjectTable.find_or_add(digests, ty, () => digest_of(ty, term))
  }
and digest_of = (ty: Typ.t, term: Typ.term): string => {
  let name =
    switch (term) {
    | Var(x) => TyVar.show(x)
    | Label(name) => name
    | Atom(cls) => Atom.show_cls(cls)
    | Rec(tp, _)
    | Poly(tp, _)
    | TypAbs(tp, _) =>
      TPat.tyvars_of(tp)
      |> List.map(~f=TyVar.show)
      |> String.concat(~sep=",")
    | ProdProjection(_, label) =>
      Option.value(Label.name(label), ~default="")
    | ProofOf(_)
    | Sig(_)
    | DrvQuoteTy(_) => Typ.pretty_print(ty)
    | _ => ""
    };
  [Typ.show_cls(Typ.cls_of_term(term)), String.escaped(name)]
  @ List.map(TypGap.children(ty), ~f=digest)
  |> String.concat(~sep=" ")
  |> Stdlib.Digest.string
  |> Stdlib.Digest.to_hex;
};

let of_typ = (ty: Typ.t): t => {
  let ty = TypGap.unparen(ty);
  {
    ty,
    key: TypGap.is_gap(ty) ? "" : digest(ty),
  };
};

let typ = (s: t): Typ.t => s.ty;

let bot: t = of_typ(TypGap.gap);
let is_bot = (s: t): bool => TypGap.is_gap(s.ty);
let equal = (a: t, b: t): bool => String.equal(a.key, b.key);

let join = (ctx: Ctx.t, a: t, b: t): t =>
  if (is_bot(a)) {
    b;
  } else if (is_bot(b) || equal(a, b)) {
    a;
  } else {
    switch (TypGap.slice_join_normal(ctx, a.ty, b.ty)) {
    | Some(ty) => of_typ(ty)
    | None => String.compare(a.key, b.key) >= 0 ? a : b
    };
  };

let joinable = (ctx: Ctx.t, a: t, b: t): bool =>
  is_bot(a)
  || is_bot(b)
  || equal(a, b)
  || Option.is_some(TypGap.slice_join_normal(ctx, a.ty, b.ty));

let meet = (ctx: Ctx.t, a: t, b: t): t =>
  is_bot(a) || is_bot(b)
    ? bot : equal(a, b) ? a : of_typ(TypGap.slice_meet(ctx, a.ty, b.ty));

let diff = (ctx: Ctx.t, a: t, b: t): t =>
  is_bot(a) || equal(a, b)
    ? bot : is_bot(b) ? a : of_typ(TypGap.slice_diff(ctx, a.ty, b.ty));

let leq = (ctx: Ctx.t, a: t, b: t): bool =>
  is_bot(a) || equal(a, b) || is_bot(diff(ctx, a, b));

let written_alike = (part: t, whole: t): bool => {
  let rec alike = (part: Typ.t, whole: Typ.t): bool => {
    let (part, whole) = (TypGap.unparen(part), TypGap.unparen(whole));
    let (ps, ws) = (TypGap.children(part), TypGap.children(whole));
    TypGap.is_gap(part)
    || (
      switch (Typ.term_of(part), Typ.term_of(whole)) {
      | (Var(x), Var(y)) => TyVar.equal(x, y)
      | (Label(x), Label(y)) => String.equal(x, y)
      | (p, w) => Poly.equal(Typ.cls_of_term(p), Typ.cls_of_term(w))
      }
    )
    && List.length(ps) == List.length(ws)
    && List.for_all2_exn(ps, ws, ~f=alike);
  };
  alike(part.ty, whole.ty);
};

let joins = (ctx: Ctx.t, ss: list(t)): t =>
  List.fold(ss, ~init=bot, ~f=join(ctx));

let atoms = (s: t): list(t) =>
  if (is_bot(s)) {
    [];
  } else {
    let paths = TypGap.subterm_paths(s.ty);
    let extends = (p, o) =>
      List.length(o) > List.length(p)
      && List.equal(Int.equal, p, List.take(o, List.length(p)));
    switch (List.filter(paths, ~f=p => !List.exists(paths, ~f=extends(p)))) {
    | [] => [s]
    | leaves => List.map(leaves, ~f=p => of_typ(TypGap.spine_to(s.ty, p)))
    };
  };

let size = (s: t): int =>
  is_bot(s) ? 0 : 1 + List.length(TypGap.subterm_paths(s.ty));

let paths = (s: t): list(list(int)) => TypGap.paths(s.ty);

let of_paths = (whole: Typ.t, ps: list(list(int))): t =>
  of_typ(TypGap.keep(whole, ps));

let compare = (a: t, b: t): int => String.compare(a.key, b.key);
