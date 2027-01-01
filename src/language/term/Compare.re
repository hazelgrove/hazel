open Definition;

type judgment =
  | Equal
  | Consistent
  | More_precise
  | Keeps_meet;

type used_a_hole = Lazy.t(bool);

type answer =
  | Yes(used_a_hole)
  | No
  | Stopped;

let max_heads = 1000;

/* Uses of definitions that came up before in the comparison, at other arguments:
   two for each question. This is far beyond any type that is written for its own
   sake, and takes about a second. */
let max_uses_again = 40_000;

/* A question and its answer are cheaper than its form while it is small. This
   many heads are taken before (same) and (one) are tried and any question is
   remembered. It only repeats questions, and changes no answer: what these two
   say, (head) says too, but for tuples in a cast, where they are tried before a
   no ([run]). */
let heads_before_remembering = 50;

type question =
  | Types(judgment, value, value)
  | Paths(path, path, list(value));

/* What each of two lists has by a name. The first of a name counts. */
let by_name = (xs, ys) => {
  let map = String.Map.of_alist_reduce(~f=(first, _) => first);
  Map.merge(map(xs), map(ys), ~f=(~key as _, found) => Some(found))
  |> Map.to_alist;
};

let when_ = (condition, questions) => condition ? Some(questions) : None;

/* RULE. Two heads of which one or both are `?`. Where this says yes it says so
   whatever the other head is. */
let agree_by_a_hole = (judgment, ~first: bool, ~second: bool) =>
  switch (judgment) {
  | Equal => first && second
  | Consistent => first || second
  | More_precise
  | Keeps_meet => second
  };
let all = parts => Option.all(parts) |> Option.map(~f=List.concat);

let claim = ({ value, closed }: Part.entry(value)): TupleEntry.claim =>
  switch (value) {
  | Labeled(eq, l, _) => Written(eq, l)
  | Unlabeled(_) => closed ? Closed : Open
  };
/* Only unit and finite products of such types have just one value. A hole
   can be filled that way only if the other types allow it too. */
let unique = (s, inputs, p: path, q: path) => {
  let known = lazy(ObjectTable.create());
  let rec single = v =>
    switch (look(s, v)) {
    | { head: Unknown(_), _ } when !s.casts => true
    | { head: Prod({ entries, _ }), _ } as seen
        when Option.is_none(Question.recursive_call(s, seen)) =>
      ObjectTable.find_or_add(Lazy.force(known), v, () =>
        List.for_all(
          Lazy.force(entries), ~f=({ value, _ }: Part.entry(value)) =>
          single(TupleEntry.value(value))
        )
      )
    | _ => false
    };
  switch (Lazy.force(p.typ), Lazy.force(q.typ)) {
  | (Some(x), Some(y))
      when single(x) && single(y) && List.for_all(inputs, ~f=single) =>
    Some([
      Types(Consistent, x, y),
      ...List.map(inputs, ~f=t => Types(Consistent, t, x)),
    ])
  | _ => None
  };
};

/* Each known product contributes a constraint at every position. Keep an
   erased input for the next layer too, where more labels can be inferred. */
let argument_slots = (s, ~used, types, n) => {
  let missing = ref(None);
  let product = v =>
    switch (head_of(s, v)) {
    | Prod({ entries, _ }) => Some(Lazy.force(entries))
    | Unknown(_) when !s.casts =>
      missing := Some(v);
      None;
    | _ => None
    };
  let products = List.filter_map(types, ~f=product);
  let slot = es => {
    let place =
      List.find(es, ~f=e => !Part.is_open(e))
      |> Option.value_map(~default=TupleEntry.Open, ~f=claim);
    let values =
      List.map(es, ~f=(e: Part.entry(value)) => TupleEntry.value(e.value));
    (place, Option.to_list(missing^) @ values);
  };
  if (Option.is_some(missing^)
      || List.exists(products, ~f=List.exists(~f=Part.is_open))) {
    used := true;
  };
  switch (products) {
  | [] when Option.is_some(missing^) => Some(List.init(n, ~f=_ => slot([])))
  | [] => None
  | _ when List.exists(products, ~f=es => List.length(es) != n) => None
  | _ =>
    List.transpose_exn(products)
    |> List.map(~f=es => {
         let (place, _) as at = slot(es);
         Option.some_if(
           List.for_all(es, ~f=e => TupleEntry.may_line_up(place, claim(e))),
           at,
         );
       })
    |> Option.all
  };
};

/* A label can come from the type, the written tuple or a projection.
   A positional field cannot be named. Its type must force its value. */
let projection = (s, q, (place, types), x: TupleEntry.t(path)) => {
  let name =
    switch ((place: TupleEntry.claim)) {
    | Open =>
      switch (TupleEntry.known_label_name(x), TupleEntry.value(x).steps) {
      | (None, [Field(l), ..._]) => Some(l)
      | (name, _) => name
      }
    | Written(_, l) => Label.name(l)
    | Closed => None
    };
  switch (name) {
  | Some(l) => TupleEntry.labeled(l, field(s, q, l))
  | None =>
    let typ =
      List.find(types, ~f=t =>
        switch (head_of(s, t)) {
        | Unknown(_) => false
        | _ => true
        }
      )
      |> Option.first_some(_, List.hd(types));
    Grammar.Unlabeled(at_root(Nobody, lazy(typ)));
  };
};

/* Each comparison consumes one written layer, even for a recursive type. */
let tuple_argument = (s, ~used, types, xs, q: path) => {
  let n = List.length(xs);
  let compare = (slots, xs, ys) => {
    let entry = ((place, types), (x, y)) => {
      let (a, b) = (TupleEntry.term_claim(x), TupleEntry.term_claim(y));
      let fits = TupleEntry.may_line_up(place);
      when_(
        fits(a) && fits(b) && TupleEntry.may_line_up(a, b),
        [Paths(TupleEntry.value(x), TupleEntry.value(y), types)],
      );
    };
    List.map2_exn(slots, List.zip_exn(xs, ys), ~f=entry) |> all;
  };
  switch (argument_slots(s, ~used, types, n)) {
  | None => None
  | Some(slots) =>
    let arrange =
      TupleEntry.arrange(~place=fst, ~entry=TupleEntry.term_claim, slots);
    let open_ =
      !s.casts
      && List.for_all(slots, ~f=((c, _)) => Poly.equal(c, TupleEntry.Open));
    switch (q.root) {
    | Tuple(ys) when List.length(ys) != n => None
    | Tuple(ys) when open_ =>
      /* With no parameter order, only common names fix a pairing,
         unless both tuples are entirely positional. */
      let named = List.filter_map(~f=TupleEntry.get_label);
      switch (by_name(named(xs), named(ys))) {
      | [] => compare(slots, xs, ys)
      | names =>
        Some(
          List.filter_map(
            names,
            ~f=
              fun
              | (_, `Both(x, y)) =>
                Some(
                  Paths(
                    TupleEntry.value(x),
                    TupleEntry.value(y),
                    [Made(Unknown(Internal))],
                  ),
                )
              | (_, `Left(_) | `Right(_)) => None,
          ),
        )
      };
    | Tuple(ys) => compare(slots, arrange(xs), arrange(ys))
    | _ =>
      switch (xs, Option.map(Lazy.force(q.typ), ~f=head_of(s))) {
      | (_, Some(Prod(_) | Unknown(_))) =>
        let xs = arrange(xs);
        compare(slots, xs, List.map2_exn(slots, xs, ~f=projection(s, q)));
      | ([x], _) when open_ => Some([Paths(TupleEntry.value(x), q, [])])
      | _ => None
      }
    };
  };
};

/* With P=(a=Int), fun (f:P -> {type T;let x:T},p:P) ->
   let _:f(p).T=f(p.a).x in 0 uses an implicit label. Erasing either
   occurrence of P must still allow p.a to supply all of p. */
let sole_field = (s, inputs, parent: path, child: path) =>
  switch (child.steps, Lazy.force(parent.typ)) {
  | ([Field(l), ..._], Some(t)) when !s.casts =>
    let may_supply = t =>
      switch (head_of(s, t)) {
      | Unknown(_) => true
      | Prod({ entries, _ }) =>
        switch (Lazy.force(entries)) {
        | [{ value, _ }] =>
          Option.exists(
            TupleEntry.known_label_name(value),
            ~f=String.equal(l),
          )
          && labels_end(s, TupleEntry.value(value))
        | _ => false
        }
      | _ => false
      };
    let key = p => Question.key_of_argument(s, Module(p));
    List.for_all([t, ...inputs], ~f=may_supply)
    && equal_key(key(field(s, parent, l)), key(child));
  | _ => false
  };

/* `P ≡ Q`, by their first names: the same root and the same steps. A path that is
   `•` was asked for before this ([run]). Arguments are asked as paths are, so that
   one which is in many places is asked once.

   RULE (the page, §6, branches). Where the things that the branches of one [branching]
   hide are put together, two agree as in [Thing.union], if their types do, with what is
   known of them forgotten. */
let same_steps = (s, ~branching, p: path, q: path): option(list(question)) => {
  let is_own = (it: Grammar.hidden(_)) =>
    Option.exists(branching, ~f=Thing.is_of(_, it.thing));
  let same_root =
    switch (p.root, q.root) {
    | (Ended(h), Ended(k)) when TyVar.equal(h.name, k.name) => Some([])
    | (Ended(h), Ended(k)) =>
      when_(
        is_own(h) && Option.is_some(Thing.union(h.thing, k.thing)),
        [Types(Consistent, of_typ(s, h.typ), of_typ(s, k.typ))],
      )
    | (Module(x), Module(y)) => when_(TyVar.equal(x, y), [])
    | (The(x), The(y)) => when_(equal_unknown(x, y), [])
    | (Literal(a), Literal(b)) => when_(Atom.equal(a, b), [])
    | (Nobody, Nobody) => Some([])
    | (
        Module(_) | Ended(_) | The(_) | Literal(_) | Tuple(_) | Unfinished(_) |
        Nobody,
        _,
      ) =>
      None
    };
  let same_step = (a, b) =>
    switch (a, b) {
    | (Field(l), Field(r)) => when_(String.equal(l, r), [])
    | (Argument(p, a), Argument(q, b)) =>
      Some([Paths(p, q, List.filter_opt([Lazy.force(a), Lazy.force(b)]))])
    | (Types(xs), Types(ys)) =>
      List.map2(xs, ys, ~f=(x, y) => Types(Equal, x, y))
      |> (
        fun
        | List.Or_unequal_lengths.Ok(questions) => Some(questions)
        | Unequal_lengths => None
      )
    | (Field(_) | Argument(_) | Types(_), _) => None
    };
  switch (same_root, List.map2(p.steps, q.steps, ~f=same_step)) {
  | (Some(_), Ok(steps)) => all([same_root, ...steps])
  | (Some(_), Unequal_lengths)
  | (None, _) => None
  };
};

/* RULE (the page, §6, branches). Where there is a gap in one of the two, they are one
   at most by a hole, if [by_a_gap] takes that, and notes it. No is only what is so
   whatever the hole is filled with: two things that branches hid are different if they
   have no [Thing.union], and one that a branch hid is no thing from outside.

   At the end of [branching] itself what is of one branch only has no gap by that: it is
   known that the others do not have it. */
let same_path =
    (s, ~branching, ~by_a_gap, p: path, q: path): option(list(question)) => {
  let has_a_gap =
    path_speaks_of(s, ~f=Thing.has_a_gap(~of_other=?branching));
  let is_from_outside = (hidden: path, other: path) =>
    switch (hidden, other.root) {
    | (
        { root: Ended({ thing: Vector(_), _ }), steps: [], _ },
        Module(_) | Ended(_) | Literal(_) | Nobody,
      ) =>
      !path_speaks_of(s, ~f=Thing.is_vector, other)
    /* One that is only read in its signature, as `ζ.K`, can be any. */
    | _ => false
    };
  let are_different =
    switch (p, q) {
    | ({ root: Ended(h), steps: [], _ }, { root: Ended(k), steps: [], _ }) =>
      Option.is_none(Thing.union(h.thing, k.thing))
    | _ => is_from_outside(p, q) || is_from_outside(q, p)
    };
  if (!has_a_gap(p) && !has_a_gap(q)) {
    same_steps(s, ~branching, p, q);
  } else if (are_different) {
    None;
  } else {
    switch (same_steps(s, ~branching, p, q)) {
    | Some(_) as questions => questions
    | None => when_(by_a_gap(), [])
    };
  };
};

/* What a claim says of the label, None if it is open. `_` is no label. */
let says = (c: TupleEntry.claim) =>
  switch (c) {
  | Open => None
  | Closed => Some(Label.NoLabel)
  | Written(_, l) => Some(Label.status(l))
  };

/* What two heads ask of their parts, None if they differ. [next]: how many
   variables were made for binders. */
let rec parts =
        (
          s,
          ~next: ref(int),
          ~same_path,
          ~partial,
          judgment,
          a: head,
          b: head,
        )
        : option(list(question)) => {
  let ask = (x, y) => Types(judgment, x, y);
  let consistent = Poly.equal(judgment, Consistent);
  let new_ = n => {
    let first = next^;
    next := first + n;
    i => New(first + i);
  };
  /* Two bodies under binders for as many types, or for any number. */
  let under = ((n1, body1, env1), (n2, body2, env2)) => {
    let by = new_(max(count(n1), count(n2)));
    let self = New(-1);
    let fits =
      switch (n1, n2) {
      | (Some(n), Some(m)) => n == m
      | (None, None) => true
      | (Some(_), None) => !Poly.equal(judgment, Equal)
      | (None, Some(_)) => consistent
      };
    when_(
      fits,
      [
        ask(
          Question.opened(s, body1, env1, ~by, ~self),
          Question.opened(s, body2, env2, ~by, ~self),
        ),
      ],
    );
  };
  switch (a, b) {
  /* A meet retains an explicit answer even inside a larger type. */
  | (Unknown(p), Unknown(Dynamic)) when Poly.equal(judgment, Keeps_meet) =>
    when_(Poly.equal(p, Grammar.Dynamic), [])
  | (Unknown(_), Unknown(_)) =>
    when_(agree_by_a_hole(judgment, ~first=true, ~second=true), [])
  | (Unknown(_), _) =>
    when_(agree_by_a_hole(judgment, ~first=true, ~second=false), [])
  | (_, Unknown(_)) =>
    when_(agree_by_a_hole(judgment, ~first=false, ~second=true), [])
  | (Atom(x), Atom(y)) => when_(Atom.equal_cls(x, y), [])
  | (DrvQuoteTy(x), DrvQuoteTy(y)) => when_(DrvSort.equal(x, y), [])
  | (Label(x), Label(y)) => when_(LabeledTuple.equal_label(x, y), [])
  | (Variable(Named(x)), Variable(Named(y))) =>
    when_(TyVar.equal(x, y), [])
  | (Variable(Unknown_var(x)), Variable(Unknown_var(y))) =>
    when_(equal_unknown(x, y), [])
  | (List(x), List(y)) => Some([ask(x, y)])
  | (Arrow(x1, y1), Arrow(x2, y2)) => Some([ask(x1, x2), ask(y1, y2)])
  | (Prod(xs), Prod(ys)) =>
    entries(s, judgment, Lazy.force(xs.entries), Lazy.force(ys.entries))
  | (Sum(xs), Sum(ys)) => constructors(~partial, judgment, xs, ys)
  | (Abs(n, x, env1), Abs(m, y, env2)) =>
    under((n, x, env1), (m, y, env2))
  | (Poly(n, x, env1), Poly(m, y, env2)) =>
    under((n, x, env1), (m, y, env2))
  /* At a kind of functions two types are equal if they are at new types. */
  | (Abs(Some(n), body, env), other)
      when Poly.equal(arity(s, other), Some(n)) =>
    let by = new_(n);
    let (one, two) = at_new_types(s, ~by, n, body, env, other);
    Some([ask(one, two)]);
  | (other, Abs(Some(n), body, env))
      when Poly.equal(arity(s, other), Some(n)) =>
    let by = new_(n);
    let (one, two) = at_new_types(s, ~by, n, body, env, other);
    Some([ask(two, one)]);
  | (Sig(x, env1), Sig(y, env2)) =>
    members(s, ~self=new_(1, 0), ~partial, judgment, (x, env1), (y, env2))
  /* Which type it is of a hidden thing is not known either. */
  | (Hidden(p, x), Hidden(q, y)) =>
    String.equal(x, y) || is_of_a_gap(a) || is_of_a_gap(b)
      ? same_path(p, q) : None
  | (Applied(f, xs), Applied(g, ys)) =>
    switch (
      parts(s, ~next, ~same_path, ~partial, judgment, f, g),
      List.map2(xs, ys, ~f=ask),
    ) {
    | (Some(fns), Ok(args)) => Some(fns @ args)
    | (Some(_) as fns, Unequal_lengths)
        when is_of_a_gap(f) || is_of_a_gap(g) => fns
    | (None, _)
    | (_, Unequal_lengths) => None
    }
  | (Hidden(_), Applied(Hidden(_) as g, _))
      when is_of_a_gap(a) || is_of_a_gap(g) =>
    parts(s, ~next, ~same_path, ~partial, judgment, a, g)
  | (Applied(Hidden(_) as f, _), Hidden(_))
      when is_of_a_gap(f) || is_of_a_gap(b) =>
    parts(s, ~next, ~same_path, ~partial, judgment, f, b)
  /* Heads of two forms: no rule has them. */
  | (
      Atom(_) | DrvQuoteTy(_) | Label(_) | Variable(_) | List(_) | Arrow(_) |
      Prod(_) |
      Sum(_) |
      Abs(_) |
      Poly(_) |
      Sig(_) |
      Hidden(_) |
      Applied(_),
      _,
    ) =>
    None
  };
}
and count = n => Option.value(n, ~default=0)
and at_new_types = (s, ~by, n, body, env, other) => (
  Question.opened(s, body, env, ~by, ~self=by(0)),
  Made(Applied(other, List.init(n, ~f=i => Unknown_type(by(i))))),
)
/* Entries are compared in place. While a program runs, two label holes are one
   only where they are written at one place. */
and entries = (s, judgment, xs, ys) => {
  let claims = List.map(~f=claim);
  let (claims1, claims2) = (claims(xs), claims(ys));
  let questions = () =>
    List.map2_exn(xs, ys, ~f=(x: Part.entry(value), y: Part.entry(value)) =>
      Types(judgment, TupleEntry.value(x.value), TupleEntry.value(y.value))
    );
  /* Whether the first tuple says of its labels what both together do. */
  let says_all = slots =>
    List.for_all2_exn(
      List.zip_exn(xs, ys),
      slots,
      ~f=((x, y), slot) => {
        let both: TupleEntry.claim =
          switch (slot) {
          | Some((eq, l)) => Written(eq, l)
          | None => x.closed || y.closed ? Closed : Open
          };
        Option.equal(Label.equal_status, says(claim(x)), says(both));
      },
    );
  switch (
    TupleEntry.line_up_all(~shared_holes=s.casts, claims1, claims2),
    judgment,
  ) {
  | (Misfit, _) => None
  | (MayFit(_), _) when s.casts => None
  | (Fit(_) | MayFit(_), Consistent) => Some(questions())
  | (Fit(slots) | MayFit(slots), More_precise | Keeps_meet) =>
    when_(says_all(slots), []) |> Option.map(~f=_ => questions())
  | (Fit(_) | MayFit(_), Equal) =>
    let same = (c, d) =>
      Option.equal(Label.equal_status, says(c), says(d));
    List.equal(same, claims1, claims2) ? Some(questions()) : None;
  };
}
/* Constructors by name. An entry that is not finished stands for any. */
and constructors = (~partial, judgment, xs, ys) => {
  let named =
    List.filter_map(
      ~f=
        fun
        | ConstructorMap.Variant(c, _, payload) => Some((c, payload))
        | BadEntry(_) => None,
    );
  let (open1, open2) = (
    ConstructorMap.has_bad_entry(xs),
    ConstructorMap.has_bad_entry(ys),
  );
  let (second_may_lack, first_may_lack, holes_agree) =
    switch (judgment) {
    | Equal => (false, false, Bool.equal(open1, open2))
    | Consistent => (open2, open1, true)
    | More_precise
    | Keeps_meet => (open2, false, !open1 || open2)
    };
  holes_agree
    ? all(
        List.map(by_name(named(xs), named(ys)), ~f=((_, found)) =>
          switch (found) {
          | `Left(_) => when_(partial || second_may_lack, [])
          | `Right(_) => when_(partial || first_may_lack, [])
          | `Both(None, None) => Some([])
          | `Both(Some(x), Some(y)) => Some([Types(judgment, x, y)])
          | `Both(Some(_), None)
          | `Both(None, Some(_)) => None
          }
        ),
      )
    : None;
}
/* Two signatures at one new self: the same names, a type with a definition
   against one with, a value against a value. A name that one lacks is done if
   that one has a hole for it. */
and members = (s, ~self, ~partial, judgment, (x, env1), (y, env2)) => {
  let at = (part, env) =>
    Question.opened(s, part, env, ~by=i => New(i), ~self);
  let ask = (one, two) => Types(judgment, at(one, env1), at(two, env2));
  let covers = (holes: Sig.holes, member) =>
    !s.casts && (Part.is_value(member) ? holes.values : holes.types);
  let ask_member = ((_, found)) =>
    switch (found) {
    | `Left(member) =>
      when_(
        partial || !Poly.equal(judgment, Equal) && covers(y.holes, member),
        [],
      )
    | `Right(member) =>
      when_(
        partial
        || Poly.equal(judgment, Consistent)
        && covers(x.holes, member),
        [],
      )
    | `Both(Part.Value(t), Part.Value(u)) => Some([ask(t, u)])
    | `Both(Manifest(t), Manifest(u)) =>
      Some([ask(Lazy.force(t.body), Lazy.force(u.body))])
    | `Both(Abstract(n), Abstract(m)) => when_(n == m, [])
    | `Both(Value(_) | Manifest(_) | Abstract(_), _) => None
    };
  /* The first says all if its holes stand for no more than the second's. */
  let holes_agree =
    switch (judgment) {
    | Equal => Sig.equal_holes(x.holes, y.holes)
    | Consistent => true
    | More_precise
    | Keeps_meet =>
      (!x.holes.values || y.holes.values) && (!x.holes.types || y.holes.types)
    };
  /* A cast can rely on a hole only where both types have it. What a filling
     could name has to be equal then. */
  let hole = (one: Part.open_item, two: Part.open_item) =>
    !Id.equal(one.site, two.site)
      ? None
      : (
        switch (
          List.map2(one.mentions, two.mentions, ~f=(t, u) =>
            one.is_whole
              ? Types(Equal, at(t, env1), at(u, env2)) : ask(t, u)
          )
        ) {
        | Ok(questions) => Some(questions)
        | Unequal_lengths => None
        }
      );
  let holes =
    if (!s.casts) {
      Some([]);
    } else {
      switch (List.map2(x.open_items, y.open_items, ~f=hole)) {
      | Ok(questions) => all(questions)
      | Unequal_lengths => None
      };
    };
  holes_agree
    ? all([
        holes,
        ...List.map(
             by_name(in_one_order(x.members), in_one_order(y.members)),
             ~f=ask_member,
           ),
      ])
    : None;
};

/* (same) for two uses of one name, without their forms. A projection
   can open a recursive family even for the first head. Try (same) with
   the forms before doing that work. */
let same_before_heads = (s, a: value, b: value) =>
  switch (a, b) {
  | (
      Closure({ part: { form: Name(x), _ }, _ }),
      Closure({ part: { form: Name(y), _ }, _ }),
    ) =>
    TyVar.equal(x, y)
  | (
      Closure({ part: { form: Project(_), _ }, _ }),
      Closure({ part: { form: Project(_), _ }, _ }),
    ) =>
    equal_key(Question.key(s, a), Question.key(s, b))
  | (Closure(_) | Unknown_type(_) | Made(_), _) => false
  };

/* A type as a definition at arguments, if it is not one of these itself. */
let rec call = (s, v: value) =>
  switch (v) {
  | Closure({ part, env, _ }) =>
    let written = Question.written(s, part);
    switch (written.is) {
    | None => Some((written, env))
    | Some(what) =>
      switch (Question.argument(env, what)) {
      | Type(v) => call(s, v)
      | Module(_) => Part.impossible("a module for a type")
      }
    };
  | Unknown_type(_)
  | Made(_) => None
  };

/* RULE (one). `D(σ̄)` and `D(τ̄)`, where what goes into paths is the same on both
   sides: the rest is asked. */
let one = (~by_place=false, s, judgment, a, b): option(list(question)) =>
  switch (call(s, a), call(s, b)) {
  | (Some((d1, env1)), Some((d2, env2))) when d1.code == d2.code =>
    List.map2_exn(
      d1.params,
      d2.params,
      ~f=(x, y) => {
        let (arg1, arg2) = (
          Question.argument(env1, x.what),
          Question.argument(env2, y.what),
        );
        switch (arg1, arg2) {
        | (Type(v), Type(w)) when !x.exact => Some([Types(judgment, v, w)])
        /* Normally a different key falls through to the heads. At a
           label hole this is the last question, so ask it in full. */
        | (Module(p), Module(q)) when by_place => Some([Paths(p, q, [])])
        | (Type(v), Type(w)) when by_place => Some([Types(Equal, v, w)])
        | (Type(_) | Module(_), _) =>
          when_(
            equal_key(
              Question.key_of_argument(s, arg1),
              Question.key_of_argument(s, arg2),
            ),
            [],
          )
        };
      },
    )
    |> all
  | (Some(_) | None, _) => None
  };

/* What tells a variable of a question from others: that it is this one; or its place,
   with the form of its signature on each side where that counts ([run]). */
type told =
  | Itself(needed)
  | Its_place(option(int), option(int));

/* The one form of a question: the variables are told by where they come, in both
   sides together. */
let form = (judgment, a: key, b: key) => {
  let vars = Question.union(a.vars, b.vars);
  let of_key = ({ id, vars: own }: key) => [
    id,
    ...Question.places(own, ~among=vars),
  ];
  let shape =
    (
      switch (judgment) {
      | Equal => "="
      | Consistent => "~"
      | More_precise => "<"
      | Keeps_meet => "m"
      }
    )
    ++ String.concat(
         ~sep=",",
         List.map(of_key(a) @ [(-1), ...of_key(b)], ~f=Int.to_string),
       );
  (shape, vars);
};

/* RULE. A queue of questions, which all have to hold, and one set of those that
   were asked:

     (same)  both sides are one, or the question was asked: done.
     (one)   two uses of one definition: ask the arguments ([one]).
     (head)  otherwise note it, take both heads, and ask the parts. Heads that
             differ: no.

   A yes used a hole if a head had one, on either side, or if there is one in a type
   that (same) or (one) did not go into. A question that comes back is in the same
   queue, so it needs nothing.

   So nothing is tried and taken back. A yes is right, as all that was asked
   agrees to any depth: what is noted has its parts one deeper, and (one) asks
   for smaller types. A no comes from two heads, or from the arguments of one
   definition, each of which has a place in the type.

   It ends if no definition grows, as there are finitely many questions. If one
   does, it stops after [max_heads] of such definitions. Finitely many can still be
   too many: a definition that calls itself with seven parameters in two other
   orders comes up in 5,040 orders, and two such ones in millions of pairs. So it
   stops after [max_uses_again] too. A meet makes more of them (Typ.meet_of). */
let run = (~on_hole=?, ~branching=?, s, question): answer => {
  /* A missing sibling does not prevent pairing the other names for
     evidence. A disagreement about what a name binds does. In particular,
     a manifest and an abstract type give different meanings to every
     sibling that depends on them. The module rule checks the seal. */
  let partial = Option.is_some(on_hole);
  /* Most comparisons end with this first question. Keep the same FIFO
     order without allocating an array or sizing it for each comparison. */
  let queue = Stdlib.Queue.create();
  Stdlib.Queue.add(question, queue);
  let asked = lazy(Hash_set.Poly.create());
  /* The new variables are from 0 up. One below was in the question from the start. */
  let next = ref(0);
  /* Of those that are the self of two signatures, these. */
  let selves = lazy(Hashtbl.create((module Int)));
  let used = ref(false);
  let same_path = {
    /* Only where the whole question is whether two can be one. */
    let can_be_one =
      switch (question) {
      | Types(Equal | More_precise | Keeps_meet, _, _) => false
      | Types(Consistent, _, _)
      | Paths(_) => true
      };
    let by_a_gap = () => {
      if (can_be_one) {
        used := true;
      };
      can_be_one;
    };
    same_path(s, ~branching=can_be_one ? branching : None, ~by_a_gap);
  };
  let not_gone_into = ref([]);
  let same = v =>
    not_gone_into := [lazy(has_a_hole_or_gap(s, v)), ...not_gone_into^];
  let heads = ref(0);
  /* Which definitions these heads were of, until they are too many. Only then
     it matters which of them grow. */
  let taken = ref([]);
  let of_growing = ref(0);
  let came_up = ObjectTable.create();
  let again = ref(0);
  let take = v =>
    switch (v) {
    | Closure({ part, _ }) => taken := [part, ...taken^]
    | Unknown_type(_)
    | Made(_) => ()
    };
  let is_too_much = () => {
    if (heads^ >= max_heads) {
      List.iter(
        taken^,
        ~f=part => {
          if (Lazy.force(Question.written(s, part).grows)) {
            incr(of_growing);
          };
          switch (ObjectTable.find(came_up, part)) {
          | Some () => incr(again)
          | None => ObjectTable.set(came_up, part, ())
          };
        },
      );
      taken := [];
    };
    of_growing^ >= max_heads || again^ >= max_uses_again;
  };
  let rec go = () =>
    switch (Stdlib.Queue.take_opt(queue)) {
    | None => Yes(lazy(used^ || List.exists(not_gone_into^, ~f=Lazy.force)))
    | Some(Types(_, a, b))
        when phys_equal(a, b) || same_before_heads(s, a, b) =>
      same(a);
      go();
    | Some(Types(judgment, a, b)) =>
      if (heads^ < heads_before_remembering) {
        by_heads(judgment, a, b);
      } else {
        let (key1, key2) = (Question.key(s, a), Question.key(s, b));
        if (equal_key(key1, key2)) {
          same(a);
          go();
        } else if (!is_new(~told_by=told_by(a, b), judgment, key1, key2)) {
          go();
        } else {
          /* Two arguments can contain the same question twice at each
             step. Remember it before decomposing either kind of pair. */
          switch (one(s, judgment, a, b)) {
          | Some(questions) =>
            same(a);
            ask(questions);
          | None => by_heads(judgment, a, b)
          };
        };
      }
    /* `•` is what any other is, by a hole. */
    | Some(Paths(p, q, _)) when is_open(s, p) || is_open(s, q) =>
      used := true;
      go();
    /* The same two cases for paths: the root and the steps, and nothing is put
       in for a parameter. */
    | Some(Paths(p, q, inputs)) =>
      let (key1, key2) = (
        Question.key_of_argument(s, Module(p)),
        Question.key_of_argument(s, Module(q)),
      );
      let types =
        List.filter_opt([Lazy.force(p.typ), Lazy.force(q.typ)]) @ inputs;
      if (equal_key(key1, key2)
          || !
               is_new(
                 ~inputs=types,
                 ~told_by=x => Itself(x),
                 Equal,
                 key1,
                 key2,
               )) {
        go();
      } else {
        let questions =
          switch (p.root, q.root) {
          | (Tuple(xs), _) => tuple_argument(s, ~used, types, xs, q)
          | (_, Tuple(ys)) => tuple_argument(s, ~used, types, ys, p)
          | _ =>
            switch (unique(s, inputs, p, q)) {
            | Some(_) as yes => yes
            | None
                when
                  sole_field(s, inputs, p, q) || sole_field(s, inputs, q, p) =>
              used := true;
              Some([]);
            | None => same_path(p, q)
            }
          };
        switch (questions) {
        | Some(questions) => ask(questions)
        | None => No
        };
      };
    }
  /* RULE. A question is remembered under all that its answer depends on. Of a variable
     that a binder made only its place counts. So it does of a self, or a type that comes
     back to itself would not, but for a function that is called and its argument: these
     are told by their types too ([unique], [tuple_argument]). The form of the signature
     says which types in it are, whatever its variables are. Two arguments that are asked
     for alone have these types as their [inputs]: a pair can agree at `?` and differ at
     Int. */
  and told_by = (a, b) => {
    let given = v =>
      lazy(
        List.filter_map(needs(s, v), ~f=({ what, given, _ }) =>
          Option.some_if(given, what)
        )
      );
    let (given1, given2) = (given(a), given(b));
    let read = (given, what, signature) =>
      Option.some_if(
        List.mem(Lazy.force(given), what, ~equal=equal_needed),
        Question.key(s, signature).id,
      );
    fun
    | An_unknown(New(i)) as x when i >= 0 =>
      switch (Hashtbl.find(Lazy.force(selves), i)) {
      | Some((one, two)) =>
        Its_place(read(given1, x, one), read(given2, x, two))
      | None => Its_place(None, None)
      }
    /* Told by itself, whatever it is, it is taken for no other. */
    | x => Itself(x);
  }
  and is_new = (~inputs=[], ~told_by, judgment, key1, key2) => {
    let (shape, vars) = form(judgment, key1, key2);
    let form = (
      List.map(inputs, ~f=Question.key(s)),
      shape,
      List.map(vars, ~f=told_by),
    );
    let asked = Lazy.force(asked);
    let is_new = !Hash_set.mem(asked, form);
    Hash_set.add(asked, form);
    is_new;
  }
  and ask = questions => {
    List.iter(questions, ~f=q => Stdlib.Queue.add(q, queue));
    go();
  }
  /* Two labels that nobody knows are one only where they are written at one
     place, which their heads do not tell. */
  and by_place = (judgment, a, b) =>
    if (equal_key(Question.key(s, a), Question.key(s, b))) {
      same(a);
      go();
    } else {
      switch (one(~by_place=true, s, judgment, a, b)) {
      | Some(questions) =>
        same(a);
        ask(questions);
      | None => No
      };
    }
  and by_heads = (judgment, a, b) => {
    incr(heads);
    take(a);
    take(b);
    if (is_too_much()) {
      Stopped;
    } else {
      let (head1, head2) = (head_of(s, a), head_of(s, b));
      if (is_a_hole(head1) || is_a_hole(head2)) {
        used := true;
        switch (on_hole) {
        | None => ()
        | Some(record) =>
          let at = (~from_left, head: head, other: head, v) =>
            switch (head) {
            | Unknown(Infer(id, path)) =>
              record(~from_left, id, path, s, other, v)
            /* Gradual holes and concrete heads have no variable. */
            | _ => ()
            };
          at(~from_left=false, head1, head2, b);
          at(~from_left=true, head2, head1, a);
        };
      };
      switch (head1, head2) {
      | (Sig(_), Sig(_)) =>
        Hashtbl.set(Lazy.force(selves), ~key=next^, ~data=(a, b))
      /* No other head has a self. */
      | _ => ()
      };
      switch (parts(s, ~next, ~same_path, ~partial, judgment, head1, head2)) {
      | Some(questions) => ask(questions)
      /* A failed sibling does not veto evidence from the remaining parts.
         Only evidence collection ignores the overall judgment. */
      | None when Option.is_some(on_hole) => go()
      | None when s.casts => by_place(judgment, a, b)
      | None => No
      };
    };
  };
  go();
};

/* A growing recursive call can double an argument at every step.
   Hold the closures until the judgment ends. If it stops, reading them
   back as syntax would expand an unbounded family of obligations. */
let evidence = (ctx, a, b, ~on_limit, ~on_hole) => {
  let s = scope(~casts=false, ctx);
  let seen = ref([]);
  let remember = (~from_left, id, path, _, head, v) =>
    seen := [(from_left, id, path, head, v), ...seen^];
  switch (
    run(
      ~on_hole=remember,
      s,
      Types(Consistent, of_typ(s, a), of_typ(s, b)),
    )
  ) {
  | Stopped =>
    List.iter(seen^, ~f=((from_left, id, path, _, _)) =>
      on_limit(~from_left, id, path)
    )
  | Yes(_)
  | No =>
    List.iter(List.rev(seen^), ~f=((from_left, id, path, head, v)) =>
      on_hole(~from_left, id, path, s, head, v)
    )
  };
};

/* Most questions are settled by the two heads as they are written: `?` is compared
   with something, or one word with itself. These have the answers of the rules
   ([agree_by_a_hole], and two equal atoms in [parts]) without a queue. What is
   written another way, as by a name, can still have the same head, so no other
   answer is given here. A word is told without its part. */
let types =
    (
      ~casts=false,
      ~branching=?,
      judgment,
      ctx,
      a: TermBase.Typ.t,
      b: TermBase.Typ.t,
    )
    : answer => {
  let written = (ty: TermBase.Typ.t) =>
    switch (Grammar.written(ty).term) {
    /* Keeps_meet must see the other head, which can be a hole
       behind a name. Leave this case to [parts]. */
    | Unknown(Dynamic) when Poly.equal(judgment, Keeps_meet) =>
      `Part(Part.of_typ(ty))
    | Unknown(_) => `Hole
    | Atom(c) => `Atom(c)
    | _ =>
      let part = Part.of_typ(ty);
      switch (part.form) {
      | Unknown(_) => `Hole
      | _ => `Part(part)
      };
    };
  let is_hole =
    fun
    | `Hole => true
    | `Atom(_)
    | `Part(_) => false;
  switch (written(a), written(b)) {
  | (`Atom(c), `Atom(d)) when Atom.equal_cls(c, d) =>
    Yes(Lazy.from_val(false))
  | (x, y)
      when agree_by_a_hole(judgment, ~first=is_hole(x), ~second=is_hole(y)) =>
    Yes(Lazy.from_val(true))
  | (x, y) =>
    let s = scope(~casts, ctx);
    let of_written = (ty, written) =>
      switch (written) {
      | `Part(part) => value(s, part, [])
      | `Hole
      | `Atom(_) => of_typ(s, ty)
      };
    run(
      ~branching?,
      s,
      Types(judgment, of_written(a, x), of_written(b, y)),
    );
  };
};

let paths = (~branching=?, ctx, p: TermBase.Typ.t, q: TermBase.Typ.t) => {
  let s = scope(ctx);
  switch (path_of_typ(s, p), path_of_typ(s, q)) {
  | (Some(p), Some(q)) => run(~branching?, s, Paths(p, q, []))
  | (Some(_) | None, _) => No
  };
};

type fit =
  | As_it_is
  | Entries(list(fit))
  | Members({
      values: list((string, fit)),
      others_fit: bool,
    })
  | Misfit
  | Undecided;

let rec does_fit =
  fun
  | As_it_is => true
  | Entries(fits) => List.for_all(fits, ~f=does_fit)
  | Members({ values, others_fit }) =>
    others_fit && List.for_all(values, ~f=((_, fit)) => does_fit(fit))
  | Misfit
  | Undecided => false;

/* What [fits] has found of two things so far. */
type finding = {mutable is: found}
and found =
  | Settled(fit)
  | Of_entries(list(finding))
  | Of_members(list((string, finding)), bool);

/* RULE (the page, §5). `σ` fits `ρ`, for a thing of type σ of which something is
   known. If `σ ~ ρ`, every `@` forgotten, it fits. If not, by parts: a tuple
   against a tuple; `Σ` without a path against `Σ′`, where the types agree as in
   §4 at a new `ζ`; and `Σ@P` against `Σ′`, both read at `P`: the same names, where
   one that is missing is done at a hole; for `T(ā) = τ′` of `Σ′`, `P.T(ā) ~ τ′`;
   for an abstract `T` of `Σ′`, `P.T(ā)` is abstract and `P`'s own `T`, `P′.T(ā)`
   with `P′ ≡ P`; and `m`'s type fits `m`'s, at `P.m`. So where `Σ` says
   `type U = T`, no abstract `U` is met: that they are one is not hidden by passing
   the module on, only by a signature that is written at it.

   [seal]: the same, but `Σ` may have more members, and an abstract `T` takes any
   definition of its arity. `Σ′` is read at the definitions of `Σ` here.

   In both, a name of `Σ′` is read with what is known of the parts of `Σ`, so
   `{ module I = A; let x = A.x }` has an `x : I.T`.

   What is still to be looked at is in a queue, outer parts first. Where the types
   of two signatures do not fit, or a member is missing, nothing below can make them
   fit, and it is not gone into. Coming back to a signature counts for the limit, as
   it is at a longer path each time.

   [holes]: those of the module itself, where it is written out. */
let fits = (~seal, ~holes, ctx, known, a: TermBase.Typ.t, b: TermBase.Typ.t) => {
  let s = scope(ctx);
  let used = ref([]);
  let use = hole => used := [hole, ...used^];
  let is_yes = question =>
    switch (run(s, question)) {
    | Yes(hole) =>
      use(hole);
      true;
    | No
    | Stopped => false
    };
  let is_consistent = (a, b) => is_yes(Types(Consistent, a, b));
  /* These are apart from what [run] makes, which starts at 0 and goes up, and from the
     -1 of [parts]. */
  let next = ref(-1);
  let new_ = () => {
    next := next^ - 1;
    New(next^);
  };
  let at_new = (known, a) => at_known(s, The(new_()), known, a);
  /* The body of a type function at new types. */
  let applied_to_new = (n, body, env) => {
    let args = Array.init(n, ~f=_ => new_());
    let types = Array.map(args, ~f=x => Unknown_type(x));
    (args, head_of(s, value(s, body, [Args(types), ...env])));
  };
  let is_a_path = (p: path) =>
    switch (p.root) {
    | The(New(_)) => false
    | The(Around(_) | Self_around(_) | Self_outside(_))
    | Module(_)
    | Ended(_)
    | Literal(_)
    | Tuple(_)
    | Unfinished(_)
    | Nobody => true
    };
  let returns = Hashtbl.Poly.create();
  let returned = ref(0);
  let comes_back = (a, b) =>
    switch (look(s, a).at, look(s, b).at) {
    | (Closure(a), Closure(b)) =>
      let pair = (a.part.id, b.part.id);
      if (Hashtbl.mem(returns, pair)) {
        incr(returned);
      } else {
        Hashtbl.set(returns, ~key=pair, ~data=());
      };
    | (Closure(_) | Made(_) | Unknown_type(_), _) => ()
    };
  /* Whether a definition is [p]'s own hidden type of this name. A `?` can be. */
  let is_own = (p, name, n, definition) => {
    let is_hole = head => {
      let is =
        switch (head) {
        | Unknown(_) => true
        | _ => false
        };
      if (is) {
        use(lazy(true));
      };
      is;
    };
    let is_hidden_at_p =
      fun
      | Hidden(_) as its => is_consistent(Made(Hidden(p, name)), Made(its))
      | _ => false;
    switch (head_of(s, definition)) {
    | Abs(Some(m), body, env) when n == m =>
      switch (applied_to_new(n, body, env)) {
      | (args, Applied(fn, given)) =>
        is_hidden_at_p(fn)
        && List.for_alli(given, ~f=(i, v) =>
             switch (look(s, v).at) {
             | Unknown_type(x) => equal_unknown(args[i], x)
             | Closure(_)
             | Made(_) => false
             }
           )
      | (_, head) => is_hole(head)
      }
    | head =>
      is_hole(head)
      || Poly.equal(arity(s, head), Some(n))
      && is_hidden_at_p(head)
    };
  };
  let is_erased = definition => {
    let head =
      switch (head_of(s, definition)) {
      | Abs(Some(n), body, env) => snd(applied_to_new(n, body, env))
      | head => head
      };
    switch (head) {
    | Unknown(Erased(_)) => true
    | _ => false
    };
  };
  let queue = Queue.create();
  let found = ref([]);
  /* What is found of a part, now or when it is its turn. [go_on]: whether it is of
     use to look at its parts. */
  let look_at = (~go_on=true, ~holes=Sig.no_holes, p, a, b) => {
    let finding = { is: Settled(Misfit) };
    switch (run(s, Types(Consistent, a, b))) {
    | Yes(hole) =>
      use(hole);
      finding.is = Settled(As_it_is);
    | No when go_on => Queue.enqueue(queue, (finding, holes, p, a, b))
    | No => ()
    /* No difference was found up to the limit. By parts the same is asked, at a
       path, and it would be stopped there too. */
    | Stopped => finding.is = Settled(Undecided)
    };
    found := [finding, ...found^];
    finding;
  };
  let by_entries = (p, xs: Part.tuple(value), ys: Part.tuple(value)) => {
    let (xs, ys) = (Lazy.force(xs.entries), Lazy.force(ys.entries));
    switch (
      TupleEntry.line_up_all(List.map(xs, ~f=claim), List.map(ys, ~f=claim))
    ) {
    | Misfit => Settled(Misfit)
    | Fit(_)
    | MayFit(_) =>
      Of_entries(
        List.mapi(
          List.zip_exn(xs, ys),
          ~f=(i, (x: Part.entry(value), y: Part.entry(value))) => {
            let (a, b) = (
              TupleEntry.value(x.value),
              TupleEntry.value(y.value),
            );
            look_at(at_new(Known.entry(p.about, i), a), a, b);
          },
        ),
      )
    };
  };
  let by_members =
      (~holes, p, (x: Part.signature, env1), b, (y: Part.signature, env2)) => {
    let read = (p, part: Part.t, env) =>
      value(s, part, List.is_empty(part.around) ? [] : [Self(p), ...env]);
    let of_a = part => read(p, part, env1);
    /* As in §4 each signature is read at its own definitions. */
    let as_declared = seal || is_a_path(p);
    let of_b = {
      let p =
        as_declared
          ? p
          : {
            ...p,
            typ: lazy(Some(b)),
          };
      part => read(p, part, env2);
    };
    let covers = (holes: Sig.holes, member) =>
      Part.is_value(member) ? holes.values : holes.types;
    let body = ({ body, _ }: Part.definition) => Lazy.force(body);
    let type_fits = (name, x: Part.member, y: Part.member) =>
      switch (x, y) {
      | (Manifest(t), Manifest(u)) =>
        is_consistent(of_a(body(t)), of_b(body(u)))
      | (Abstract(n), Abstract(m)) => n == m
      | (Manifest(t), Abstract(n)) =>
        let definition = of_a(body(t));
        seal
          ? TypKind.consistent(
              kind(s, definition),
              TypKind.of_param_count(n),
            )
          : is_a_path(p) && is_own(p, name, n, definition);
      | (Abstract(_), Manifest(u)) =>
        let expected = of_b(body(u));
        is_a_path(p)
        && is_consistent(Made(Hidden(p, name)), expected)
        /* The signature remembers a type that is hidden no longer, once the
           module has run (the page, §7). */
        || is_erased(expected);
      | (Value(_), _)
      | (_, Value(_)) => Part.impossible("a value and a type by one name")
      };
    let (values, others) =
      List.partition_map(
        by_name(in_one_order(x.members), in_one_order(y.members)),
        ~f=((name, found)) => {
          let name = String.drop_prefix(name, 1);
          switch (found) {
          | `Left(member) => Either.Second(seal || covers(y.holes, member))
          | `Right(member) =>
            Second(covers(x.holes, member) || covers(holes, member))
          | `Both(Part.Value(t), Part.Value(u)) => First((name, t, u))
          | `Both(x, y) => Second(type_fits(name, x, y))
          };
        },
      );
    let others_fit = List.for_all(others, ~f=Fn.id);
    Of_members(
      List.map(values, ~f=((name, t, u)) =>
        (
          name,
          look_at(~go_on=others_fit, field(s, p, name), of_a(t), of_b(u)),
        )
      ),
      others_fit,
    );
  };
  let rec go = () =>
    switch (Queue.dequeue(queue)) {
    | None => ()
    | Some((finding, holes, p, a, b)) =>
      comes_back(a, b);
      finding.is =
        returned^ >= max_heads
          ? Settled(Undecided)
          : {
            let (head1, head2) = (head_of(s, a), head_of(s, b));
            use(
              lazy(
                is_a_hole(head1)
                || is_a_hole(head2)
                || holes.values
                || holes.types
              ),
            );
            switch (head1, head2) {
            | (Prod(xs), Prod(ys)) => by_entries(p, xs, ys)
            | (Sig(x, env1), Sig(y, env2)) =>
              by_members(~holes, p, (x, env1), b, (y, env2))
            /* Nothing else has a module as its part. */
            | _ => Settled(Misfit)
            };
          };
      go();
    };
  let (a, b) = (of_typ(s, a), of_typ(s, b));
  let whole = look_at(~holes, at_new(known, a), a, b);
  go();
  /* A part was found after what it is a part of. So each is settled before that is
     asked for, however deep they are. */
  let settled = finding =>
    switch (finding.is) {
    | Settled(fit) => fit
    | Of_entries(_)
    | Of_members(_) => Misfit
    };
  let differs = ref(false);
  let is_undecided = ref(false);
  List.iter(found^, ~f=finding =>
    switch (finding.is) {
    | Settled(As_it_is) => ()
    | Settled(Undecided) => is_undecided := true
    | Settled(_) => differs := true
    | Of_entries(parts) =>
      finding.is = Settled(Entries(List.map(parts, ~f=settled)))
    | Of_members(values, others_fit) =>
      if (!others_fit) {
        differs := true;
      };
      finding.is =
        Settled(
          Members({
            values: List.map(values, ~f=((x, part)) => (x, settled(part))),
            others_fit,
          }),
        );
    }
  );
  /* A difference is one, whatever was not looked at. */
  (
    ! is_undecided^ ? settled(whole) : differs^ ? Misfit : Undecided,
    lazy(List.exists(used^, ~f=Lazy.force)),
  );
};

/* The one form of the question whether two types are consistent, and what the
   variables in it stand for. */
let question = (~casts, ctx, a: TermBase.Typ.t, b: TermBase.Typ.t) => {
  let s = scope(~casts, ctx);
  let (a, b) = (
    Question.key(s, of_typ(s, a)),
    Question.key(s, of_typ(s, b)),
  );
  form(Consistent, a, b);
};
