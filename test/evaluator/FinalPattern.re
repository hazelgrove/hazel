/* Does a pattern have enough information to select its branch?
   No bindings, substitution, evaluation or probe effects. A contradiction
   selects the next rule. A missing observation blocks the whole choice. */
open Language;
module Types = Test_Statics_ElabTypes;

type decision =
  | Select
  | ThroughHole
  | Next
  | Blocked;

/* Every part of a tuple or list literal must agree. One contradiction
   suffices to rule the pattern out, even with another field missing. */
let together = (a, b) =>
  switch (a, b) {
  | (Next, _)
  | (_, Next) => Next
  | (Blocked, _)
  | (_, Blocked) => Blocked
  | (ThroughHole, _)
  | (_, ThroughHole) => ThroughHole
  | (Select, Select) => Select
  };

let decide = yes => yes ? Select : Next;

/* A pattern's unwritten label and a bare ? in a product type accept any
   label. Written names and explicit nonlabels are demands. If all names
   are known, they can identify the fields independently of position. */
type order('a) =
  | Ordered(list('a))
  | Undecided
  | Different;

let fit = (~open_slot, ps, es, p, e) =>
  if (open_slot(p)) {
    Select;
  } else {
    switch (TupleEntry.label_status(p), TupleEntry.label_status(e)) {
    /* A hole cannot repeat a name on its own side. */
    | (Named(n), UnknownLabel) => FinalOps.may_hide(es, n) ? Blocked : Next
    | (UnknownLabel, Named(n)) => FinalOps.may_hide(ps, n) ? Blocked : Next
    | (UnknownLabel, _)
    | (_, UnknownLabel) => Blocked
    | (a, b) => decide(Poly.equal(a, b))
    };
  };

/* Each requested name picks out one field. Other fields must already
   be in place, with a definite absence of a label on both sides. */
let by_name = (~place, ~entry, ps, es) => {
  let names =
    List.filter_map(ps, ~f=p =>
      switch ((place(p): Label.status)) {
      | Named(n) => Some(n)
      | NoLabel
      | UnknownLabel => None
      }
    );
  if (List.contains_dup(names, ~compare=String.compare)) {
    Different;
  } else {
    let picked =
      List.map2_exn(ps, es, ~f=(p, e) =>
        switch (place(p), entry(e): Label.status) {
        | (Named(n), Named(_)) =>
          List.find(es, ~f=e => Poly.equal(entry(e), Label.Named(n)))
        | (NoLabel, NoLabel) => Some(e)
        | (Named(_), NoLabel | UnknownLabel)
        | (NoLabel, Named(_) | UnknownLabel)
        | (UnknownLabel, Named(_) | NoLabel | UnknownLabel) => None
        }
      );
    Option.value_map(Option.all(picked), ~default=Different, ~f=es =>
      Ordered(es)
    );
  };
};

let order = (~open_slot, ps, es) =>
  if (List.length(ps) != List.length(es)) {
    Different;
  } else {
    switch (
      List.fold2_exn(ps, es, ~init=Select, ~f=(a, p, e) =>
        together(a, fit(~open_slot, ps, es, p, e))
      )
    ) {
    | Select
    | ThroughHole => Ordered(es)
    | Blocked => Undecided
    | Next =>
      by_name(
        ~place=
          p =>
            open_slot(p) ? Label.UnknownLabel : TupleEntry.label_status(p),
        ~entry=TupleEntry.label_status,
        ps,
        es,
      )
    };
  };

let type_order = (ts, es) =>
  order(~open_slot=t => Poly.equal(Typ.label_claim(t), Open), ts, es);

/* A name occurring exactly once on each side fixes a pair. Repetitions
   cannot choose an order, but must still agree in the order chosen. */
type slot =
  | Unique(string)
  | Plain
  | Flexible;

let may_reorder = (~open_slot, ps, es) => {
  let slots = (open_slot, entries) => {
    let names = List.filter_map(entries, ~f=TupleEntry.known_label_name);
    List.map(
      entries,
      ~f=e => {
        let slot =
          switch (TupleEntry.label_status(e)) {
          | Named(n) when List.count(names, ~f=String.equal(n)) == 1 =>
            Unique(n)
          | NoLabel when !open_slot(e) => Plain
          | _ => Flexible
          };
        (slot, e);
      },
    );
  };
  let left = slots(open_slot, ps);
  let right = slots(_ => false, es);
  let named = ((s, _)) =>
    switch (s) {
    | Unique(_) => true
    | Plain
    | Flexible => false
    };
  let remaining = (xs, ys) =>
    List.filter(xs, ~f=x =>
      !named(x) || !List.Assoc.mem(ys, fst(x), ~equal=Poly.equal)
    );
  /* Each remaining name needs a different flexible slot opposite.
     Use the first field that leaves enough slots for the other names. */
  let accepts = (xs, ys) => {
    let spare =
      List.count(xs, ~f=((s, _)) => Poly.equal(s, Flexible))
      > List.count(ys, ~f=named);
    ((s, _), y) =>
      switch (s) {
      | Flexible => spare || named(y)
      | Plain
      | Unique(_) => !named(y)
      };
  };
  let rec possible = (xs, ys) =>
    switch (xs) {
    | [] => List.is_empty(ys)
    | [x, ...rest] =>
      let here = accepts(xs, ys);
      let there = accepts(ys, xs);
      switch (List.findi(ys, ~f=(_, y) => here(x, y) && there(y, x))) {
      | None => false
      | Some((i, (_, e))) =>
        !Poly.equal(fit(~open_slot, ps, es, snd(x), e), Next)
        && possible(rest, List.filteri(ys, ~f=(j, _) => i != j))
      };
    };
  possible(remaining(left, right), remaining(right, left));
};

/* The same product demand can occur in a cast or in a pattern. A
   possible match of the existing label always precludes a lift. */
let product = (~lifts, ts, fields, whole) => {
  let order =
    Option.value_map(fields, ~default=Different, ~f=type_order(ts));
  let singleton =
    switch (fields) {
    | Some([_]) => true
    | _ => false
    };
  switch (order, ts) {
  | (Different, [Labeled(_, { term: Label(name), _ }, inner)])
      when lifts(~singleton, inner) =>
    Ordered([TupleEntry.labeled(name, whole)])
  | _ => order
  };
};

let entries = (v: Exp.t) =>
  switch (v.term) {
  | Tuple(es) => Some(es)
  | _ => None
  };

/* A name can take even a failed cast. A tuple pattern needs the fields
   that the annotations expose, from inside to out. When a cast lifts
   the whole value, its earlier demands follow it into the new field. */
let tuple_fields = (~lifts, ~passes, v, annotations) => {
  let rec fields = (es, prior, remaining) =>
    switch (remaining) {
    | [] => es
    | [t, ...rest] =>
      switch (Types.head(t)) {
      | Prod(ts) =>
        switch (product(~lifts=lifts(v), ts, es, (v, prior))) {
        | Ordered(es) =>
          let es =
            List.map2_exn(es, ts, ~f=(e, t) =>
              TupleEntry.map(
                ((v, tys)) => (v, [TupleEntry.value(t), ...tys]),
                e,
              )
            );
          fields(Some(es), [t, ...prior], rest);
        | Undecided
        | Different => None
        }
      | ty when Option.is_none(es) && passes(v, t, ty) =>
        fields(None, [t, ...prior], rest)
      /* A failed cast cannot reveal fields under another annotation. */
      | _ => None
      }
    };
  let start =
    Option.map(entries(v), ~f=List.map(~f=TupleEntry.map(v => (v, []))));
  fields(start, [], List.rev(annotations));
};

let rec observe =
        (~tuple_fields, ~annotations=[], p: Pat.t, v: Exp.t): decision => {
  let observe = observe(~tuple_fields);
  /* A cast to ? asks nothing, including inside an annotated field. */
  let annotations =
    List.filter(annotations, ~f=t =>
      !Typ.written_unknown(Typ.strip_wrappers(t))
    );
  let accepts = f => List.for_all(annotations, ~f=t => f(Types.head(t)));
  let element = t =>
    switch (Types.head(t)) {
    | List(u) => Some(u)
    /* Any other concrete outer type obstructs a list pattern. */
    | _ => None
    };
  let on_list = f =>
    switch (Util.OptUtil.traverse(element, annotations)) {
    | Some(ts) => f(observe(~annotations=ts))
    | None => Blocked
    };
  let constructor = (name, payload) => {
    let fits = t =>
      List.for_all(annotations, ~f=Typ.is_consistent(Ctx.empty, t));
    switch (v.term) {
    | Constructor(c, Some(Some(t))) when fits(t) =>
      decide(String.equal(c, name) && Option.is_none(payload))
    | Ap(_, { term: Constructor(c, Some(Some(schema))), _ }, arg)
        when
          switch (Typ.written_term(schema)) {
          | Arrow(_, t) => fits(t)
          | _ => false
          } =>
      switch (payload) {
      | Some(p) when String.equal(c, name) =>
        let args =
          List.filter_map(annotations, ~f=t =>
            Option.bind(Typ.get_sum_constructors(Ctx.empty, t), ~f=m =>
              Option.join(ConstructorMap.get_entry(c, m))
            )
          );
        observe(~annotations=args, p, arg);
      | None
      | Some(_) => Next
      }
    /* There is no visible tag of the demanded sum. */
    | _ => Blocked
    };
  };
  switch (p.term) {
  | TypeParams(_) => Blocked
  | EmptyHole
  | MultiHole(_)
  | Invalid(_) => ThroughHole
  | Var(_)
  | Wild => Select
  | Parens(p)
  | Projector(_, p) => observe(~annotations, p, v)
  | Asc(p, t) => observe(~annotations=[t, ...annotations], p, v)
  | Atom(a) =>
    let cls = Atom.cls_of_t(a);
    switch (v.term) {
    | Atom(b)
        when
          Atom.equal_cls(cls, Atom.cls_of_t(b))
          && accepts(t => Poly.equal(t, Atom(cls))) =>
      decide(Atom.equal(a, b))
    /* A different atom class does not refute a literal of this class. */
    | _ => Blocked
    };
  | LabelLit(name) =>
    switch (v.term) {
    | LabelLit(n) when accepts(t => Poly.equal(t, Label(n))) =>
      decide(String.equal(n, name))
    /* The literal needs a label. */
    | _ => Blocked
    }
  | Constructor(c, _) => constructor(c, None)
  | Qualified(_) =>
    switch (Pat.ctr_name(p)) {
    | Some(c) => constructor(c, None)
    | None => Blocked
    }
  | Ap(head, p) =>
    switch (Pat.ctr_name(head)) {
    | Some(c) => constructor(c, Some(p))
    | None => Blocked
    }
  | ListLit(ps) =>
    on_list(check => {
      let rec compare_prefix = (ps, v: Exp.t) =>
        switch (v.term, ps) {
        | (Cons(_, _, _), []) => Next
        | (Cons(x, tail, _), [p, ...rest]) =>
          together(check(p, x), compare_prefix(rest, tail))
        | (ListLit((vs, _)), _) =>
          List.length(vs) != List.length(ps)
            ? Next
            : List.fold2_exn(ps, vs, ~init=Select, ~f=(a, p, v) =>
                together(a, check(p, v))
              )
        /* The rest of the length and its elements are unknown. */
        | _ => Blocked
        };
      compare_prefix(ps, v);
    })
  | Cons(h, t) =>
    on_list(check => {
      let cons = (x, xs) =>
        together(check(h, x), observe(~annotations, t, xs));
      switch (v.term) {
      | ListLit(([], _)) => Next
      | ListLit(([x, ...xs], ty)) => cons(x, Exp.temp(ListLit((xs, ty))))
      | Cons(x, xs, _) => cons(x, xs)
      /* No exposed head or tail. */
      | _ => Blocked
      };
    })
  | Tuple(ps) =>
    switch (tuple_fields(v, annotations)) {
    | Some(fields) when List.length(ps) == List.length(fields) =>
      let open_slot = (p: TupleEntry.t(Pat.t)) =>
        switch (p) {
        | Unlabeled(_) => true
        | Labeled(_) => false
        };
      switch (order(~open_slot, ps, fields)) {
      | Ordered(fields) =>
        List.fold2_exn(
          ps,
          fields,
          ~init=Select,
          ~f=(a, p, e) => {
            let (v, annotations) = TupleEntry.value(e);
            together(a, observe(~annotations, TupleEntry.value(p), v));
          },
        )
      | Undecided => Blocked
      | Different =>
        let singleton =
          switch (ps, fields) {
          | ([p], [e]) =>
            Option.is_some(TupleEntry.known_label_name(p))
            && Poly.equal(TupleEntry.label_status(e), NoLabel)
          | _ => false
          };
        singleton || may_reorder(~open_slot, ps, fields) ? Blocked : Next;
      };
    /* Even the tuple's arity is a demand. */
    | _ => Blocked
    }
  };
};
