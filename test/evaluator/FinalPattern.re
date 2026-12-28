/* Does a pattern have enough information to select its branch?
   No bindings, substitution, evaluation or probe effects. A contradiction
   selects the next rule. A missing observation blocks the whole choice. */
open Language;
module Types = Test_Statics_ElabTypes;

type decision =
  | Select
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

let order = (~open_slot, ps, es) => {
  let label = TupleEntry.label_status;
  let name = TupleEntry.known_label_name;
  let fit = (p, e) =>
    if (open_slot(p)) {
      Select;
    } else {
      switch (label(p), label(e)) {
      | (UnknownLabel, _)
      | (_, UnknownLabel) => Blocked
      | (a, b) => decide(Poly.equal(a, b))
      };
    };
  if (List.length(ps) != List.length(es)) {
    Different;
  } else {
    switch (
      List.fold2_exn(ps, es, ~init=Select, ~f=(a, p, e) =>
        together(a, fit(p, e))
      )
    ) {
    | Select => Ordered(es)
    | Blocked => Undecided
    | Next =>
      let names = List.filter_map(ps, ~f=name);
      if (List.length(names) == List.length(ps)
          && !List.contains_dup(names, ~compare=String.compare)) {
        switch (
          Util.OptUtil.traverse(
            n =>
              List.find(es, ~f=e =>
                Option.exists(name(e), ~f=String.equal(n))
              ),
            names,
          )
        ) {
        | Some(es) => Ordered(es)
        | None => Different
        };
      } else {
        Different;
      };
    };
  };
};

let type_order = (ts, es) =>
  order(~open_slot=t => Poly.equal(Typ.label_claim(t), Open), ts, es);

/* With a partial set of names, another order may be possible but cannot
   be chosen yet. Count the labels that only a hole could supply. */
let may_reorder = (ps, es) => {
  let need = List.filter_map(ps, ~f=TupleEntry.known_label_name);
  let have = List.filter_map(es, ~f=TupleEntry.known_label_name);
  let missing =
    List.count(need, ~f=n => !List.mem(have, n, ~equal=String.equal));
  let plain =
    List.count(es, ~f=e => Poly.equal(TupleEntry.label_status(e), NoLabel));
  let explicit = List.count(ps, ~f=TupleEntry.is_explicit_nonlabel);
  missing
  + Int.max(0, explicit - plain)
  <= List.count(es, ~f=TupleEntry.label_unknown);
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
    List.filter(annotations, ~f=t => !Typ.is_unknown(Typ.strip_wrappers(t)));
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
    | Ap(
        _,
        { term: Constructor(c, Some(Some({ term: Arrow(_, t), _ }))), _ },
        arg,
      )
        when fits(t) =>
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
  | EmptyHole
  | MultiHole(_)
  | Invalid(_)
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
  | Ap(head, p) =>
    switch (Pat.ctr_name(head)) {
    | Some(c) => constructor(c, Some(p))
    | None => Blocked
    }
  | ListLit(ps) =>
    on_list(check => {
      let rec length = (n, v: Exp.t) =>
        switch (v.term) {
        | Cons(_, tail, _) => n == 0 ? Next : length(n - 1, tail)
        | ListLit((vs, _)) => List.length(vs) == n ? Select : Next
        /* An indeterminate tail need not have a known length. */
        | _ => Blocked
        };
      switch (v.term) {
      | ListLit((vs, _)) when List.length(vs) == List.length(ps) =>
        List.fold2_exn(ps, vs, ~init=Select, ~f=(a, p, v) =>
          together(a, check(p, v))
        )
      /* Even an indeterminate cons can rule out a shorter pattern. */
      | _ => length(List.length(ps), v)
      };
    })
  | Cons(h, t) =>
    on_list(check => {
      let cons = (x, xs) =>
        switch (check(h, x)) {
        | Select => observe(~annotations, t, xs)
        | Next => Next
        | Blocked => Blocked
        };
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
        singleton || may_reorder(ps, fields) ? Blocked : Next;
      };
    /* Even the tuple's arity is a demand. */
    | _ => Blocked
    }
  };
};
