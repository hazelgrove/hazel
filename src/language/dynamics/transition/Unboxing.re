open Util;

/* What is unboxing?

   When you have an expression of type list, and it's finished evaluating,
   is it a list literal? Sadly not necessarily, it might be:

    - an indeterminate list cons: e.g. 1 :: ?
    - an indet term in a ascription to a list type

    Unboxing is the process of turning a list literal into a list literal if it is a list literal, or giving up if it is not a list literal.
    It may give up in two distinct ways:
    - IndetMatch: Due to holes in the expression it may or may not match the unboxing request
                  depending on possible substitutions of the holes.
                  e.g. 1 :: ? might match a list of length 3 (LitLitn(3))
                  or   ? : [Int] might match a list (of any length)
    - DoesNotMatch: Could not possibly match the unboxing request
                  e.g. 1 :: ? definitely does NOT match a list of length 0 (ListLitn(0))

    Note unboxing only works one layer deep, if we have a list of lists then
    the inner lists may still have indet ascriptions around them after unboxing.
    */

type unboxed_tfun =
  | TypFun(TPat.t, Exp.t, option(string), option(Environment.t(Exp.t)));

[@deriving show({ with_path: false })]
type unboxed_fun =
  | Constructor(string)
  /* With the environment of the closure it came in, if any. */
  | Fun(Pat.t, Exp.t, [@show.opaque] option(Environment.t(Exp.t)))
  | BuiltinFun(string)
  | DeferredAp(DHExp.t, list(TupleEntry.t(DHExp.t)));

/* What a labeled projection reaches into: a tuple's entries, or the
   elements of a list, each projected in turn, with their type */
type projection_target =
  | Entries(list(TupleEntry.t(DHExp.t)))
  | Elements(list(DHExp.t), Typ.t);

type unbox_request('a) =
  | Atom(Atom.kind('a)): unbox_request('a)
  | Label: unbox_request(string)
  | Tuple(int): unbox_request(list(DHExp.t)) // Positional: indet if any entry may carry a label
  | TupleEntriesN(int): unbox_request(list(TupleEntry.t(DHExp.t)))
  | ListLit: unbox_request((list(DHExp.t), Typ.t)) // Unboxes to a known length list LITERAL. Not all list final forms land in this category (e.g. Cons: 1 :: ?)
  | ListLitn(int): unbox_request(list(DHExp.t)) // This request is used for performance reasons to prevent matching lists of the wrong length and for matching list lits against cons expressions
  | Cons: unbox_request((DHExp.t, DHExp.t))
  | SumNoArg(string): unbox_request(unit)
  | SumWithArg(string): unbox_request(DHExp.t)
  | Variant: unbox_request((string, option(DHExp.t)))
  | TypFun: unbox_request(unboxed_tfun)
  | Fun: unbox_request(unboxed_fun)
  | TupleElementPivot(LabeledTuple.label)
    : unbox_request((LabeledTuple.label, list(TupleEntry.t(DHExp.t))))
  | LabeledTupleProjection(LabeledTuple.label)
    : unbox_request(projection_target)
  | TupleEntries: unbox_request(list(TupleEntry.t(DHExp.t)));

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type unboxed('a) =
  | DoesNotMatch
  | IndetMatch
  | Matches('a);

let ( let* ) = (x: unboxed('a), f: 'a => unboxed('b)): unboxed('b) =>
  switch (x) {
  | IndetMatch => IndetMatch
  | DoesNotMatch => DoesNotMatch
  | Matches(x) => f(x)
  };

/* Data can have value wrappers around it, but a failed cast must
   never reveal a constructor or payload as though it had succeeded. */
let readable = d => {
  let v = DHExp.strip_value_layers(~casts=false, d);
  let data = DHExp.strip_value_wrappers(v);
  phys_equal(data, v) || Ascriptions.is_finished(v) ? Some(data) : None;
};

/* This function has a different return type depending on what kind of request
   it is given. This unfortunately uses a crazy OCaml feature called GADTS, but
   it avoids having to write a separate unbox function for each kind of request.
   */

let rec unbox: type a. (unbox_request(a), DHExp.t) => unboxed(a) =
        (request, expr) => {
  switch (request, DHExp.term_of(expr)) {
  /* $e and $v could have any type, but are indet */
  | (_, Constructor(c, _)) when String.is_prefix(c, ~prefix="$") =>
    IndetMatch

  | (Label, LabelLit(l)) => Matches(l)
  | (LabeledTupleProjection(l), Tuple(ds)) =>
    switch (TupleEntry.find(l, ds)) {
    | Some(_) => Matches(Entries(ds))
    /* an entry whose label is unknown may yet be filled with it */
    | None => IndetMatch
    }
  | (LabeledTupleProjection(_), ListLit((ds, ty))) =>
    Matches(Elements(ds, ty))
  | (TupleElementPivot(l), Tuple(ds)) =>
    let pivot_value = entry =>
      switch (TupleEntry.label_status(entry)) {
      | Named(name) when String.equal(name, l) =>
        Some(TupleEntry.value(entry))
      | Named(_)
      | NoLabel
      | UnknownLabel => None
      };
    switch (ListUtil.find_with_rest(pivot_value, ds)) {
    | Some((pivot, rest)) =>
      let* name = unbox(Atom(String), DHExp.strip_ascriptions(pivot));
      Matches((name, rest));
    /* A label not known yet could still name the pivot */
    | None when List.exists(~f=TupleEntry.label_unknown, ds) => IndetMatch
    | None => DoesNotMatch
    };
  | (TupleEntries, Tuple(ds)) => Matches(ds)
  /* Base types are always already unboxed because of the ITCastID rule*/
  | (Atom(r), Atom(x)) =>
    switch (Atom.unbox(r, x)) {
    | Some(x) => Matches(x)
    | None => IndetMatch
    }

  /* Lists can be either lists or cons with indet tail */
  | (ListLit, ListLit((l, ty))) => Matches((l, ty))
  | (ListLitn(n), ListLit((l, _))) when ListUtil.is_length(n, l) =>
    Matches(l)
  | (ListLitn(_), ListLit(_)) => DoesNotMatch
  /* A cons final form is always indet, so either does NOT match or indet matches with a listliteral*/
  | (ListLitn(0), Cons(_)) => DoesNotMatch // Cons is not an empty list
  | (ListLitn(n), Cons(x, xs, _)) =>
    let* tail = unbox(ListLitn(n - 1), xs);
    Matches([x, ...tail]);
  | (ListLit, Cons(_)) => IndetMatch // Without length of ListLit we cannot know

  | (Cons, ListLit(([x, ...xs], ty))) =>
    Matches((x, ListLit((xs, ty)) |> DHExp.fresh))
  | (Cons, ListLit(([], _))) => DoesNotMatch
  | (Cons, Cons(x, xs, _)) => Matches((x, xs))
  /* Tuples  */
  /* Positional, for parameters whose entries take no label: statics rejects a
     labeled one, so it stays indet. A parameter with a `?` entry takes any
     label, and asks for TupleEntriesN. */
  | (Tuple(n), Tuple(t)) when List.length(t) == n =>
    switch (OptUtil.traverse(TupleEntry.unlabeled_value, t)) {
    | Some(vs) => Matches(vs)
    | None => IndetMatch
    }
  | (Tuple(_), Tuple(_)) => IndetMatch
  | (TupleEntriesN(n), Tuple(t)) when List.length(t) == n => Matches(t)
  | (TupleEntriesN(_), Tuple(_)) => IndetMatch
  /* Sum constructors can be either sum constructors or sum constructors
     applied to some value  */
  /* A known function still waiting for its argument is no data. */
  | (Variant, Constructor(_, Some(Some(_))))
      when !Ascriptions.is_nullary(expr) =>
    IndetMatch
  | (Variant, Constructor(name, _)) => Matches((name, None))
  | (Variant, Ap(_, fn, arg)) =>
    switch (readable(fn)) {
    | Some({ term: Constructor(name, _), _ } as ctor)
        when !Ascriptions.is_nullary(ctor) =>
      Matches((name, Some(arg)))
    | Some(_)
    | None => IndetMatch
    }
  | (SumNoArg(name1), Constructor(name2, _))
      when String.equal(name1, name2) =>
    Matches()
  | (SumNoArg(_), Constructor(_)) => DoesNotMatch
  /* One that takes no argument, given one, is no value. */
  | (
      SumNoArg(_) | SumWithArg(_),
      Ap(_, { term: Constructor(_), _ } as d, _),
    )
      when Ascriptions.is_nullary(d) =>
    IndetMatch
  | (SumNoArg(_), Ap(_, { term: Constructor(_), _ }, _)) => DoesNotMatch
  | (SumWithArg(_), Constructor(_)) => DoesNotMatch
  | (SumWithArg(name1), Ap(_, { term: Constructor(name2, _), _ }, d3))
      when String.equal(name1, name2) =>
    Matches(d3)
  | (SumWithArg(_), Ap(_, { term: Constructor(_), _ }, _)) => DoesNotMatch
  /* One that takes an argument it was not given. */
  | (SumNoArg(_) | SumWithArg(_), Asc({ term: Constructor(_), _ } as d, _))
      when !Ascriptions.is_nullary(d) =>
    DoesNotMatch
  /* Function-like things can look like the following when values */
  | (Fun, Constructor(name, _)) => Matches(Constructor(name)) // Perhaps we should check if the constructor actually is a function?
  | (Fun, Closure(env', { term: Fun(dp, d3, _, _), _ })) =>
    Matches(Fun(dp, d3, Some(env')))
  | (Fun, Fun(dp, d3, _, _)) => Matches(Fun(dp, d3, None))
  | (Fun, BuiltinFun(name)) => Matches(BuiltinFun(name))
  | (Fun, DeferredAp(d1, ds)) => Matches(DeferredAp(d1, ds))

  /* TypFun-like things can look like the following when values */
  | (TypFun, Closure(env', { term: TypFun(utpat, tfbody, name), _ })) =>
    Matches(TypFun(utpat, tfbody, name, Some(env')))
  | (TypFun, TypFun(utpat, tfbody, name)) =>
    Matches(TypFun(utpat, tfbody, name, None))
  /* Forms that are the wrong type of value - these cases indicate an error */
  | (
      _,
      Atom(_) | DrvQuote(_) | LabelLit(_) | Constructor(_) | BuiltinFun(_) |
      Deferral(_) |
      DeferredAp(_) |
      ListLit(_) |
      Cons(_) |
      Tuple(_) |
      Asc(_) |
      TypFun(_, _, _) |
      Ap(_, { term: Constructor(_), _ }, _),
    ) =>
    switch (request) {
    | Atom(Bool)
    | Atom(SInt)
    | Atom(Int)
    | Atom(Float)
    | Atom(String)
    | Atom(Nat)
    | Label
    | Tuple(_)
    | TupleEntriesN(_)
    | ListLit
    | ListLitn(_)
    | Cons
    | SumNoArg(_)
    | TupleElementPivot(_)
    | LabeledTupleProjection(_)
    | TupleEntries
    | SumWithArg(_)
    | Variant
    | Fun
    | TypFun => IndetMatch
    }

  /* Forms that are not yet or will never be a value */
  | (
      _,
      Invalid(_) | Undefined | EmptyHole | MultiHole(_) | DynamicErrorHole(_) |
      Var(_) |
      Let(_) |
      Theorem(_) |
      Forall(_) |
      Fun(_, _, _, _) |
      TypAp(_) |
      FixF(_) |
      TyAlias(_) |
      Use(_) |
      Ap(_) |
      If(_) |
      Seq(_) |
      Test(_) |
      HintedTest(_) |
      Filter(_) |
      Closure(_) |
      Parens(_) |
      Projector(_) |
      ListConcat(_) |
      TupleExtension(_) |
      Dot(_) |
      UnOp(_) |
      BinOp(_) |
      LivelitName(_) |
      Match(_) |
      Module(_) |
      ModuleExp(_),
    ) =>
    IndetMatch
  };
};

/* A dot either returns one value directly, maps over rows, or is stuck. */
type selection =
  | Selected(DHExp.t)
  | Rows(string, list(DHExp.t), Typ.t)
  | Unresolved;
let select = (d, label) =>
  switch (Label.name(label)) {
  | None => Unresolved
  | Some(name) =>
    switch (Ascriptions.module_member(d, name)) {
    | Some(v) => Selected(v)
    | None =>
      switch (unbox(LabeledTupleProjection(name), d)) {
      | Matches(Entries(ds)) =>
        switch (
          List.filter(ds, ~f=entry =>
            Option.equal(
              String.equal,
              TupleEntry.known_label_name(entry),
              Some(name),
            )
          )
        ) {
        | [entry] => Selected(TupleEntry.value(entry))
        | []
        | [_, _, ..._] => Unresolved
        }
      | Matches(Elements(ds, row)) => Rows(name, ds, row)
      | IndetMatch
      | DoesNotMatch => Unresolved
      }
    }
  };

let read_data = (request: unbox_request('a), d): option('a) =>
  Option.bind(readable(d), ~f=data =>
    switch (unbox(request, data)) {
    | Matches(x) => Some(x)
    | DoesNotMatch
    | IndetMatch => None
    }
  );

/* Positional payloads used by the Html mapper and the renderer.
   The tuple request enforces both the arity and absence of labels. */
let read_pair = d =>
  switch (read_data(Tuple(2), d)) {
  | Some([a, b]) => Some((a, b))
  /* The request rejects every other length. */
  | Some(_)
  | None => None
  };

let read_triple = d =>
  switch (read_data(Tuple(3), d)) {
  | Some([a, b, c]) => Some((a, b, c))
  /* The request rejects every other length. */
  | Some(_)
  | None => None
  };

/* Evaluation can leave a cons spine or a concatenation when its tail
   cannot be read. Keep the unknown remainder intact for html_map. */
let list_prefix = d => {
  let rec loop = (rev, d) =>
    switch (readable(d)) {
    | Some({ term: ListConcat(left, right, ty), _ } as concat) =>
      switch (read_data(ListLit, left)) {
      | Some((xs, from)) =>
        /* Apply the same element casts as Transition's ListConcat. */
        loop(
          List.rev_append(Ascriptions.cast_elements(xs, ~from, ty), rev),
          right,
        )
      | None =>
        let (known, tail) = loop(rev, left);
        switch (tail) {
        | Some(rest) => (
            known,
            Some({
              ...concat,
              term: Grammar.ListConcat(rest, right, ty),
            }),
          )
        | None => loop(List.rev(known), right)
        };
      }
    | Some({ term: Cons(x, xs, _), _ }) => loop([x, ...rev], xs)
    | Some({ term: ListLit((xs, _)), _ }) => (
        List.rev_append(rev, xs),
        None,
      )
    /* No more items are known, even if the tail is an error. */
    | Some(_)
    | None => (List.rev(rev), Some(d))
    };
  loop([], d);
};
