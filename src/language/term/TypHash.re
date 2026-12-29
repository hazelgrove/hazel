/* A number for each type, the same for two copies of it and for no other type.

   What it is for: answering a question about two types -- is_consistent,
   say -- once per pair of types, however many copies of them come by. The
   evaluator asks is_consistent of a constructor's own sum type against the
   type it is ascribed, for every constructor application it ascribes, every
   step; the two are copies of the same sum type. On the livelits branch,
   whose Html views are trees of such applications, the answers were 88% of
   a click on a drawing editor in Firefox.

   A type's number is found in a table by what the type is made of: its form
   and the numbers of its parts ([key]). What is not there yet gets the next
   number. The parts have their numbers already, so two types with one number
   have the same form and the same parts, all the way down. That is exact: no
   number is computed from what it stands for, so no two types can meet in one.
   (These were hashes once, and two types with one hash were taken to be the
   same. That this is unlikely is no reason to have it.)

   What a number leaves out: ids, and of a `?` how it came about, with what its
   hole holds, which can be an expression. Callers whose answer depends on that
   must not use this, or look at it too (Typ.applied_once). Binder names count,
   so alpha-equivalent types have two numbers: a missed reuse, never a wrong
   one. A type holding an expression, a signature or projector data gets no
   number (None), and callers then compute as if there were no cache. */
type t = int;

type key =
  /* A form, before any of its parts. */
  | Tag(int)
  /* What has the first number, with one more part, which has the second. */
  | And(t, t)
  /* The leaves, each kind apart from the others and as it is. */
  | Int(int)
  | Name(string)
  | Variable(TyVar.t)
  | Atom(Atom.cls)
  | Quote(DrvSort.t);

/* Each key is small, so that all of it counts for its place in the table, and
   the size of the table is what it takes. Keys are compared in full. */
let numbers: Hashtbl.Poly.t(key, t) = Hashtbl.Poly.create(~size=1024, ());
/* It only goes up: a number is never given again, also when the table starts
   over. */
let last = ref(0);
let number = (key: key): t =>
  Hashtbl.find_or_add(
    numbers,
    key,
    ~default=() => {
      incr(last);
      last^;
    },
  );

let of_int = (n: int): t => number(Int(n));
let of_string = (s: string): t => number(Name(s));
let of_tyvar = (x: TyVar.t): t => number(Variable(x));
let tag = (n: int): t => number(Tag(n));
/* The parts are added one by one. A tuple has the number that a longer one has
   on the way, after the same entries. That confuses nothing: the longer one
   ends with another number, and [And] says which of the two is the beginning
   and which the part. */
let combine = (n: int, parts: list(t)): t =>
  List.fold(parts, ~init=tag(n), ~f=(before, part) =>
    number(And(before, part))
  );

/* Each object's number, or that it has none. VALID until the table starts over
   ([start_over]): names are numbered as they are, and ids are left out. So who
   keeps an answer by number has to see to two things: that the names in the
   types mean the same wherever it is asked, and that the answer is right for
   types with other ids and another provenance of `?`. */
let of_objects: ref(ObjectTable.t(TermBase.Typ.t, option(t))) =
  ref(ObjectTable.create());

/* How many keys a run may find in the table, and how many it may leave. */
let kept = 200_000;
let most = 2_000_000;
/* Ints have 32 bits under js_of_ocaml. Half of the numbers are left for what is
   numbered between two looks at this. */
let last_given = 0x3FFFFFFF;

let start_over = (~kept=kept, ()): unit =>
  if (Hashtbl.length(numbers) > kept) {
    Hashtbl.clear(numbers);
    /* A type numbered before would have another number than its copy. */
    of_objects := ObjectTable.create();
  };

/* Only under js_of_ocaml: elsewhere nothing is remembered. And not when one run
   has filled the table, or when the numbers are used up. No type has a number
   then, not even one that had, so callers compute as if there were no cache. */
let on_js =
  switch (Stdlib.Sys.backend_type) {
  | Other("js_of_ocaml") => true
  | Native
  | Bytecode
  | Other(_) => false
  };
let gives_numbers = (): bool =>
  on_js && Hashtbl.length(numbers) < most && last^ < last_given;

let rec hash = (ty: TermBase.Typ.t): option(t) =>
  gives_numbers()
    ? ObjectTable.find_or_add(of_objects^, ty, () => compute(ty)) : None
and compute = (ty: TermBase.Typ.t): option(t) => {
  open Util.OptUtil.Syntax;
  let all = (n, tys) => {
    let+ hs = Option.all(List.map(tys, ~f=hash));
    combine(n, hs);
  };
  switch (ty.term) {
  | Unknown(_) => Some(tag(1))
  | Atom(c) => Some(combine(2, [number(Atom(c))]))
  | DrvQuoteTy(s) => Some(combine(3, [number(Quote(s))]))
  | Var(x) => Some(combine(4, [of_tyvar(x)]))
  | List(t) => all(5, [t])
  | Arrow(a, b) => all(6, [a, b])
  | Sum(m) =>
    let+ entries =
      Option.all(
        List.map(
          ~f=
            (v: ConstructorMap.variant(TermBase.Typ.t)) =>
              switch (v) {
              | Variant(c, _, None) => Some(combine(31, [of_string(c)]))
              | Variant(c, _, Some(t)) =>
                let+ h = hash(t);
                combine(32, [of_string(c), h]);
              | BadEntry(t) =>
                let+ h = hash(t);
                combine(33, [h]);
              },
          m,
        ),
      );
    combine(7, entries);
  | Prod(ts) =>
    let+ entries = Option.all(List.map(ts, ~f=entry));
    combine(8, entries);
  | Label(l) => Some(combine(10, [of_string(l)]))
  | Parens(t) => all(12, [t])
  | Rec(p, t) =>
    let* hp = tpat(p);
    let+ ht = hash(t);
    combine(14, [hp, ht]);
  | Poly(p, t) =>
    let* hp = tpat(p);
    let+ ht = hash(t);
    combine(15, [hp, ht]);
  | ProdProjection(t, l) =>
    let* ht = hash(t);
    let+ hl = label(l);
    combine(16, [ht, hl]);
  | ProdExtension(a, b) => all(17, [a, b])
  | TypAbs(p, t) =>
    let* hp = tpat(p);
    let+ ht = hash(t);
    combine(18, [hp, ht]);
  | TypParamAp(a, b) => all(19, [a, b])
  | TypTuple(ts) => all(20, ts)
  | Deferral => Some(tag(30))
  | Projector(_)
  | ProofOf(_)
  | Sig(_) => None
  };
}
/* A labeled entry differs from its value alone, and an explicit `_ =`
   from no label at all: types equal only up to these hash apart, which
   costs a missed reuse and never a wrong one. */
and entry =
    (e: Grammar.tuple_entry(IdTagged.IdTag.t, TermBase.Typ.t)): option(t) =>
  switch (e) {
  | Unlabeled(t) => hash(t)
  | Labeled(_, l, t) =>
    open Util.OptUtil.Syntax;
    let* hl = label(l);
    let+ ht = hash(t);
    combine(11, [hl, ht]);
  }
and label = (l: TermBase.Label.t): option(t) =>
  switch (l.term) {
  | Label(name) => Some(combine(27, [of_string(name)]))
  | ExplicitNonlabel => Some(tag(9))
  | EmptyHole => Some(tag(28))
  | Invalid(s) => Some(combine(29, [of_string(s)]))
  | MultiHole(_) => None
  }
and tpat = (p: TermBase.TPat.t): option(t) => {
  Util.OptUtil.Syntax.(
    switch (p.term) {
    | Var(x) => Some(combine(21, [of_tyvar(x)]))
    | EmptyHole => Some(tag(22))
    | Invalid(s) => Some(combine(23, [of_string(s)]))
    | Param(head, ps) =>
      let* hh = tpat(head);
      let+ hps = Option.all(List.map(ps, ~f=tpat));
      combine(24, [hh, ...hps]);
    | Tuple(ps) =>
      let+ hps = Option.all(List.map(ps, ~f=tpat));
      combine(25, hps);
    | Parens(p) =>
      let+ hp = tpat(p);
      combine(26, [hp]);
    | MultiHole(_) => None
    }
  );
};
