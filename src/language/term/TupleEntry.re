/* An entry of a tuple: a value, labeled or not (Grammar.tuple_entry). */

[@deriving (show({ with_path: false }), sexp, yojson)]
type t('e) = Grammar.tuple_entry(IdTagged.IdTag.t, 'e);

let value: t('e) => 'e =
  fun
  | Labeled(_, _, v)
  | Unlabeled(v) => v;

let map = (f: 'e1 => 'e2, entry: t('e1)): t('e2) =>
  switch (entry) {
  | Labeled(eq, l, v) => Labeled(eq, l, f(v))
  | Unlabeled(v) => Unlabeled(f(v))
  };

/* The entry's label name, if it is labeled with a well-formed one */
let known_label_name: t('e) => option(LabeledTuple.label) =
  fun
  | Labeled(_, l, _) => Label.name(l)
  | Unlabeled(_) => None;

/* NoLabel covers both a plain entry and an explicit `_` */
type label_status =
  Label.status = | Named(LabeledTuple.label) | NoLabel | UnknownLabel;

let label_status: t('e) => label_status =
  fun
  | Unlabeled(_) => NoLabel
  | Labeled(_, l, _) => Label.status(l);

let label_unknown = (entry: t('e)): bool =>
  switch (label_status(entry)) {
  | UnknownLabel => true
  | Named(_)
  | NoLabel => false
  };

let is_explicit_nonlabel = (entry: t('e)): bool =>
  switch (entry) {
  | Labeled(_, { term: ExplicitNonlabel, _ }, _) => true
  | Labeled(_)
  | Unlabeled(_) => false
  };

/* An unlabeled entry and `_=` mean the same at run time; a tuple of one entry
   needs the mark to be one. */
let drop_explicit_nonlabel =
    (~on_drop: 'e => 'e=Fn.id, entries: list(t('e))): list(t('e)) =>
  switch (entries) {
  | []
  | [_] => entries
  | [_, _, ..._] =>
    List.map(
      entries,
      ~f=
        fun
        | Grammar.Labeled(_, { term: ExplicitNonlabel, _ }, v) =>
          Grammar.Unlabeled(on_drop(v))
        | (Labeled(_) | Unlabeled(_)) as entry => entry,
    )
  };

/* A written label with its `=`, as Labeled holds them; None if the entry has
   none */
type slot = option((IdTagged.IdTag.t, Label.t));

/* What an entry says about its label */
type claim =
  | Written(IdTagged.IdTag.t, Label.t)
  | Open
  | Closed;

let claim = (~unwritten: 'e => claim, entry: t('e)): claim =>
  switch (entry) {
  | Labeled(eq, l, _) => Written(eq, l)
  | Unlabeled(v) => unwritten(v)
  };

let term_claim = (entry: t('e)): claim =>
  claim(~unwritten=_ => Open, entry);

/* A literal's entries after setting aside repeated labels. An atom or
   other single expression written as the field has no entries of its own. */
type source('e) =
  | Literal(list(t('e)))
  | Typed;

let has_named_entry = entries =>
  List.exists(entries, ~f=entry => Option.is_some(known_label_name(entry)));

let may_add_labels =
  fun
  /* The written slot may turn out to be the requested singleton
     itself. It is too early to wrap it in another one. */
  | Literal([entry]) when label_unknown(entry) => false
  | Literal(entries) => !has_named_entry(entries)
  | Typed => false;

let claim_at = source =>
  may_add_labels(source) ? term_claim : claim(~unwritten=_ => Closed);

let value_claim = entry => claim_at(Typed, entry);

/* The provenance of an unlabeled product entry's type if it is unknown,
   seen through projectors. Parentheses are not seen through: a
   parenthesized unknown is the type of an unlabeled entry, and takes no
   label. */
let rec type_unknown = (ty: TermBase.Typ.t): option(TermBase.type_provenance) =>
  switch (ty.term) {
  | Unknown(p) => Some(p)
  | Projector(_, ty) => type_unknown(ty)
  | Parens(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Prod(_)
  | Label(_)
  | Rec(_)
  | Poly(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Deferral
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypeMember(_)
  | Sig(_) => None
  };

/* Of a type without a written label, only a bare `?` leaves the label of its
   values open. */
let type_claim = (entry: t(TermBase.Typ.t)): claim =>
  claim(
    ~unwritten=ty => Option.is_some(type_unknown(ty)) ? Open : Closed,
    entry,
  );

let both_or_neither_open =
    (e1: t(TermBase.Typ.t), e2: t(TermBase.Typ.t)): bool =>
  switch (type_claim(e1), type_claim(e2)) {
  | (Open, Open)
  | (Closed | Written(_), Closed | Written(_)) => true
  | (Open, Closed | Written(_))
  | (Closed | Written(_), Open) => false
  };

/* A `_` would close it too, but the program may have written none, and a cast
   gives it to the value, which would then show it. */
let close_type_if =
    (closed: bool, entry: t(TermBase.Typ.t)): t(TermBase.Typ.t) =>
  switch (type_claim(entry)) {
  | Open when closed =>
    map(
      (ty): TermBase.Typ.t =>
        {
          term: Parens(ty),
          annotation: IdTagged.IdTag.temp(),
        },
      entry,
    )
  | Open
  | Closed
  | Written(_) => entry
  };

let type_is_closed = (entry: t(TermBase.Typ.t)): bool =>
  switch (type_claim(entry)) {
  | Closed => true
  | Open
  | Written(_) => false
  };

type lined_up =
  | Agree(slot)
  | Differ
  | NotKnownYet(slot);

let line_up = (c1: claim, c2: claim): lined_up =>
  switch (c1, c2) {
  | (Open, Written(eq, l))
  | (Written(eq, l), Open) => Agree(Some((eq, l)))
  | (Open, Open | Closed)
  | (Closed, Open | Closed) => Agree(None)
  | (Written(eq, l), Closed)
  | (Closed, Written(eq, l)) =>
    switch (Label.status(l)) {
    | NoLabel => Agree(Some((eq, l)))
    | Named(_) => Differ
    | UnknownLabel => NotKnownYet(None)
    }
  | (Written(eq1, l1), Written(eq2, l2)) =>
    switch (Label.status(l1), Label.status(l2)) {
    | (Named(n1), Named(n2)) =>
      LabeledTuple.equal_label(n1, n2) ? Agree(Some((eq1, l1))) : Differ
    | (NoLabel, NoLabel) => Agree(Some((eq1, l1)))
    | (Named(_), NoLabel)
    | (NoLabel, Named(_)) => Differ
    | (UnknownLabel, Named(_) | NoLabel | UnknownLabel) =>
      NotKnownYet(Some((eq2, l2)))
    | (Named(_) | NoLabel, UnknownLabel) => NotKnownYet(Some((eq1, l1)))
    }
  };

let may_line_up = (c1: claim, c2: claim): bool =>
  switch (line_up(c1, c2)) {
  | Agree(_)
  | NotKnownYet(_) => true
  | Differ => false
  };

/* The name an entry's label is known to be, if it has one */
let claimed_name = (c: claim): option(LabeledTuple.label) =>
  switch (c) {
  | Written(_, l) => Label.name(l)
  | Open
  | Closed => None
  };

/* Some of a tuple's labels: its known names, and whether there is a label
   hole among them */
type some_labels = {
  names: list(LabeledTuple.label),
  a_hole: bool,
};

/* Whether one of the names is the given one, asked of many: they are put in a
   set once the first is asked for */
let is_one_of = (names: unit => list(LabeledTuple.label)) => {
  let contains =
    lazy(
      switch (names()) {
      | [] => (_ => false)
      | [name] => String.equal(name)
      | names =>
        let set = Hash_set.of_list((module String), names);
        (name => Hash_set.mem(set, name));
      }
    );
  name => Lazy.force(contains, name);
};

/* Whether a name is on several of the entries that have these names */
let is_repeated_name = (names: unit => list(LabeledTuple.label)) =>
  is_one_of(() => LabeledTuple.get_duplicate_labels_base(names()));

let has_repeated_label = (entries: list(t('e))): (t('e) => bool) =>
  switch (entries) {
  | []
  | [_] => (_ => false)
  | [_, _, ..._] =>
    let is_repeated =
      is_repeated_name(() => List.filter_map(entries, ~f=known_label_name));
    (entry => Option.exists(known_label_name(entry), ~f=is_repeated));
  };

let take_repeated_labels = (entries: list(t('e))): list(t((slot, 'e))) => {
  let is_repeated = has_repeated_label(entries);
  List.map(entries, ~f=entry =>
    switch (entry) {
    | Grammar.Labeled(eq, l, v) when is_repeated(entry) =>
      Grammar.Unlabeled((Some((eq, l)), v))
    | Labeled(_)
    | Unlabeled(_) => map(v => (None, v), entry)
    }
  );
};

let without_repeated_labels = (entries: list(t('e))): list(t('e)) =>
  List.exists(entries, ~f=has_repeated_label(entries))
    ? List.map(take_repeated_labels(entries), ~f=map(snd)) : entries;

let close_types_as =
    (before: list(t(TermBase.Typ.t)), after: list(t(TermBase.Typ.t)))
    : list(t(TermBase.Typ.t)) => {
  let is_repeated = has_repeated_label(before);
  let close = (before, after) =>
    close_type_if(type_is_closed(before), after);
  List.map2_exn(before, after, ~f=(entry, entry') =>
    is_repeated(entry)
      ? map(
          ty => value(close(Unlabeled(value(entry)), Unlabeled(ty))),
          entry',
        )
      : close(entry, entry')
  );
};

let map_types =
    (f: TermBase.Typ.t => TermBase.Typ.t, entries: list(t(TermBase.Typ.t)))
    : list(t(TermBase.Typ.t)) =>
  close_types_as(entries, List.map(entries, ~f=map(f)));

/* The claims of a tuple's entries, as if those with a repeated label had
   none */
let without_repeated = (claims: list(claim)): list(claim) => {
  let is_repeated =
    is_repeated_name(() => List.filter_map(claims, ~f=claimed_name));
  List.map(claims, ~f=c =>
    Option.exists(claimed_name(c), ~f=is_repeated) ? Open : c
  );
};

/* Whether some valid fill of the label holes makes one of the first tuple's
   labels the same as one of the second's. A fill may not repeat a label of
   its own tuple (has_name). So a hole may be the same only as another hole,
   or as a name that its own tuple does not have. */
let may_share_label =
    (
      ~has_name1: LabeledTuple.label => bool,
      labels1: some_labels,
      ~has_name2: LabeledTuple.label => bool,
      labels2: some_labels,
    )
    : bool => {
  let may_fill = (has_name, labels, across) =>
    labels.a_hole
    && (
      across.a_hole || List.exists(across.names, ~f=name => !has_name(name))
    );
  may_fill(has_name1, labels1, labels2)
  || may_fill(has_name2, labels2, labels1);
};

type all_lined_up =
  | Fit(list(slot))
  | MayFit(list(slot))
  | Misfit;

let line_up_all =
    (~shared_holes=false, cs1: list(claim), cs2: list(claim)): all_lined_up => {
  /* Asked of two labels that are not known to agree. */
  let is_shared_hole = (c1: claim, c2: claim): bool =>
    shared_holes
    && (
      switch (c1, c2) {
      | (Written(_, l1), Written(_, l2)) =>
        Label.equal(l1, l2)
        && Id.equal(IdTagged.hole_site(l1), IdTagged.hole_site(l2))
      | (Open | Closed | Written(_), _) => false
      }
    );
  let has_name1 = is_one_of(() => List.filter_map(cs1, ~f=claimed_name));
  let has_name2 = is_one_of(() => List.filter_map(cs2, ~f=claimed_name));
  /* A label hole cannot be a name another entry of its own tuple has. */
  let ruled_out = (own_has_name, hole: claim, across: claim): bool =>
    switch (hole, across) {
    | (Written(_, l), Written(_, l')) =>
      switch (Label.status(l), Label.status(l')) {
      | (UnknownLabel, Named(name)) => own_has_name(name)
      | (UnknownLabel, NoLabel | UnknownLabel)
      | (Named(_) | NoLabel, _) => false
      }
    | (Written(_), Open | Closed)
    | (Open | Closed, _) => false
    };
  /* The labels the open entries of the other side take from this one */
  let given = (c: claim, across: claim, labels) =>
    switch (c, across) {
    | (Written(_, l), Open) =>
      switch (Label.status(l)) {
      | Named(name) => {
          ...labels,
          names: [name, ...labels.names],
        }
      | UnknownLabel => {
          ...labels,
          a_hole: true,
        }
      | NoLabel => labels
      }
    | (Written(_), Written(_) | Closed)
    | (Open | Closed, _) => labels
    };
  let rec go = (rest1, rest2, ~slots, ~all_known, ~given1, ~given2) =>
    switch (rest1, rest2) {
    | ([], []) =>
      /* A name each side gives the other would label two entries, and holes
         may be filled to make one. */
      let repeats =
        !List.is_empty(given1.names)
        && !List.is_empty(given2.names)
        && !
             Set.are_disjoint(
               String.Set.of_list(given1.names),
               String.Set.of_list(given2.names),
             );
      if (repeats) {
        Misfit;
      } else if (all_known
                 && !may_share_label(~has_name1, given1, ~has_name2, given2)) {
        Fit(List.rev(slots));
      } else {
        MayFit(List.rev(slots));
      };
    | ([], [_, ..._])
    | ([_, ..._], []) => Misfit
    | ([c1, ...rest1], [c2, ...rest2]) =>
      let go =
        go(
          rest1,
          rest2,
          ~given1=given(c1, c2, given1),
          ~given2=given(c2, c1, given2),
        );
      switch (line_up(c1, c2)) {
      | Differ => Misfit
      | Agree(slot) => go(~slots=[slot, ...slots], ~all_known)
      | NotKnownYet(slot) =>
        ruled_out(has_name1, c1, c2) || ruled_out(has_name2, c2, c1)
          ? Misfit
          : go(
              ~slots=[slot, ...slots],
              ~all_known=all_known && is_shared_hole(c1, c2),
            )
      };
    };
  let none = {
    names: [],
    a_hole: false,
  };
  go(cs1, cs2, ~slots=[], ~all_known=true, ~given1=none, ~given2=none);
};

/* How freely an entry can be placed, once no name is on both sides any more.
   Entries of one of these fit the same places. */
type freedom =
  | AnyLabel
  | AnyLabelYet
  | OneName
  | NoName;
let freedom = (c: claim): freedom =>
  switch (c) {
  | Open => AnyLabel
  | Closed => NoName
  | Written(_, l) =>
    switch (Label.status(l)) {
    | UnknownLabel => AnyLabelYet
    | Named(_) => OneName
    | NoLabel => NoName
    }
  };

let arrange =
    (
      ~place: 'p => claim,
      ~entry: 'e => claim,
      places: list('p),
      entries: list('e),
    )
    : list('e) => {
  let place_claims = without_repeated(List.map(places, ~f=place));
  let entry_claims = without_repeated(List.map(entries, ~f=entry));
  let freedoms = [AnyLabel, AnyLabelYet, OneName, NoName];
  /* How many entries have no place whatever the order, given how many places
     and entries there are of each freedom: a name fits only where any label
     does, on either side (Hall's theorem). */
  let unplaced = (n_places, n_entries) => {
    let any = n => n(AnyLabel) + n(AnyLabelYet);
    Int.max(
      0,
      Int.max(
        n_entries(OneName) - any(n_places),
        n_places(OneName) - any(n_entries),
      ),
    );
  };
  let count = (claims, f) =>
    List.count(claims, ~f=c => Poly.equal(freedom(c), f));
  let one_less = (n, f) =>
    List.map(n, ~f=((f', k)) => (f', Poly.equal(f, f') ? k - 1 : k));
  /* Fills the places in order, each with the first entry of those that leave
     the fewest entries unplaced. Entries of one freedom are alike for this,
     so there is a queue of them, with its length, for each. Of two orders as
     good it is the one written: a label that is not the place's is one error,
     where it is. */
  let fill = (places, entries) => {
    let of_ = (n, f) => List.Assoc.find_exn(n, f, ~equal=Poly.equal);
    let rec go = (places, n_places, queues, acc) =>
      switch (places) {
      | [] => List.rev(acc)
      | [place, ...places] =>
        let n_places = one_less(n_places, freedom(place));
        let n_entries = List.map(queues, ~f=((f, (n, _))) => (f, n));
        let heads =
          List.filter_map(queues, ~f=((f, (_, q))) =>
            List.hd(q)
            |> Option.map(~f=((i, claim, e)) => {
                 let left = of_(one_less(n_entries, f));
                 let cost =
                   (may_line_up(place, claim) ? 0 : 1)
                   + unplaced(of_(n_places), left);
                 ([cost, i], f, e);
               })
          );
        switch (
          List.min_elt(heads, ~compare=((key1, _, _), (key2, _, _)) =>
            List.compare(Int.compare, key1, key2)
          )
        ) {
        | None => List.rev(acc)
        | Some((_, f, e)) =>
          let queues =
            List.map(queues, ~f=((f', (n, q))) =>
              (f', Poly.equal(f, f') ? (n - 1, List.drop(q, 1)) : (n, q))
            );
          go(places, n_places, queues, [e, ...acc]);
        };
      };
    let entries = List.mapi(entries, ~f=(i, (claim, e)) => (i, claim, e));
    let queue = f => {
      let q =
        List.filter(entries, ~f=((_, claim, _)) =>
          Poly.equal(freedom(claim), f)
        );
      (f, (List.length(q), q));
    };
    go(
      places,
      List.map(freedoms, ~f=f => (f, count(places, f))),
      List.map(freedoms, ~f=queue),
      [],
    );
  };
  switch (line_up_all(place_claims, entry_claims)) {
  | Fit(_)
  | MayFit(_) => entries
  | Misfit when List.length(places) != List.length(entries) => entries
  | Misfit =>
    /* Entries go to the places of their names first. No name is left that is
       on several of them. */
    let by_name =
      List.map2_exn(
        entry_claims, List.mapi(entries, ~f=(i, e) => (i, e)), ~f=(claim, e) =>
        claimed_name(claim) |> Option.map(~f=name => (name, e))
      )
      |> List.filter_opt
      |> String.Map.of_alist_exn;
    let named =
      List.map(place_claims, ~f=claim =>
        claimed_name(claim) |> Option.bind(~f=Map.find(by_name))
      );
    let taken =
      Int.Set.of_list(List.filter_map(named, ~f=Option.map(~f=fst)));
    let left =
      List.zip_exn(entry_claims, entries)
      |> List.filteri(~f=(i, _) => !Set.mem(taken, i));
    let places_left =
      List.zip_exn(place_claims, named)
      |> List.filter_map(~f=((claim, found)) =>
           Option.is_none(found) ? Some(claim) : None
         );
    let (_, arranged) =
      List.fold_map(named, ~init=fill(places_left, left), ~f=(rest, found) =>
        switch (found, rest) {
        | (Some((_, e)), _) => (rest, Some(e))
        | (None, [e, ...rest]) => (rest, Some(e))
        | (None, []) => ([], None)
        }
      );
    List.filter_opt(arranged);
  };
};

let in_order_of_names =
    (
      ~place: 'p => claim,
      ~entry: 'e => claim,
      places: list('p),
      entries: list('e),
    )
    : option(list('e)) => {
  open Util.OptUtil.Syntax;
  let named = (claim, xs) =>
    Util.OptUtil.traverse(
      x => claimed_name(claim(x)) |> Option.map(~f=name => (name, x)),
      xs,
    );
  let* places = named(place, places);
  let* entries = named(entry, entries);
  switch (
    String.Map.of_alist(entries),
    String.Set.of_list(List.map(places, ~f=fst)),
  ) {
  | (`Ok(by_name), names)
      when
        Set.length(names) == List.length(places)
        && Set.equal(names, Map.key_set(by_name)) =>
    Some(List.map(places, ~f=((name, _)) => Map.find_exn(by_name, name)))
  | (`Ok(_) | `Duplicate_key(_), _) => None
  };
};

let cast_order = (~place, ~entry, places, entries) =>
  switch (
    line_up_all(
      ~shared_holes=true,
      List.map(places, ~f=place),
      List.map(entries, ~f=entry),
    )
  ) {
  | Fit(_) => Some(entries)
  | MayFit(_) => None
  | Misfit => in_order_of_names(~place, ~entry, places, entries)
  };

let labels_agree = (e1: t('e1), e2: t('e2)): option(bool) =>
  switch (line_up(value_claim(e1), value_claim(e2))) {
  | Agree(_) => Some(true)
  | Differ => Some(false)
  | NotKnownYet(_) => None
  };

let with_slot = (slot: slot, v: 'e): t('e) =>
  switch (slot) {
  | Some((eq, l)) => Labeled(eq, l, v)
  | None => Unlabeled(v)
  };

let combined_type_entry = (slot, left, right, ty) =>
  with_slot(slot, ty)
  |> close_type_if(type_is_closed(left) || type_is_closed(right));

/* A signature can leave the label of a pattern variable open
   (ModuleHelpers). No hole was written for that slot. */
let implicit_label = (entry: t('e)) =>
  switch (entry) {
  | Labeled(_, { term: EmptyHole, _ } as l, _) =>
    Id.is_implicit(IdTagged.hole_site(l))
  | Labeled(_)
  | Unlabeled(_) => false
  };

let inferred_label = (field: t('ty), entry: t('e)): option(Label.t) =>
  switch (field, entry) {
  | (Labeled(_, { term: Label(_) | EmptyHole, _ } as l, _), Unlabeled(_))
      when !implicit_label(field) =>
    Some(Label.for_type(l))
  | (Labeled(_) | Unlabeled(_), Labeled(_))
  | (Unlabeled(_), Unlabeled(_))
  | (Labeled(_), Unlabeled(_)) => None
  };

/* known_label_name in the shape LabeledTuple's helpers take */
let get_label = (entry: t('e)): option((LabeledTuple.label, t('e))) =>
  known_label_name(entry) |> Option.map(~f=name => (name, entry));

/* An entry labeled by statics or the evaluator rather than written by
   the user: its ids are fresh, so nothing in the syntax points at them. */
let labeled = (name: LabeledTuple.label, v: 'e): t('e) =>
  Labeled(
    IdTagged.IdTag.fresh(),
    IdTagged.fresh(Grammar.Label(name): Label.term),
    v,
  );

/* A label inferred from a hole has a fresh occurrence, but is filled at
   the written hole, just like a label copied by Exp.replace_all_ids. */
let labeled_with = (label: Label.t, v: 'e): t('e) => {
  let l =
    switch (label.term) {
    | EmptyHole =>
      IdTagged.mk_internal(
        [Id.mk_implicit(), IdTagged.hole_site(label)],
        label.term,
      )
    | Label(_)
    | Invalid(_)
    | MultiHole(_)
    | ExplicitNonlabel => IdTagged.fresh(label.term)
    };
  Labeled(IdTagged.IdTag.fresh(), l, v);
};

let find = (name: LabeledTuple.label, entries: list(t('e))): option('e) =>
  LabeledTuple.find_label(get_label, entries, name) |> Option.map(~f=value);

/* The ids of the entries' `=` tiles */
let eq_ids = (entries: list(t('e))): list(Id.t) =>
  List.concat_map(
    ~f=
      fun
      | Grammar.Labeled(eq: IdTagged.IdTag.t, _, _) => eq.ids
      | Unlabeled(_) => [],
    entries,
  );

/* The value of the entry whose `=` tile has the id */
let value_at_eq = (id: Id.t, entries: list(t('e))): option('e) =>
  List.find_map(
    ~f=
      fun
      | Grammar.Labeled(eq: IdTagged.IdTag.t, _, v) =>
        List.mem(eq.ids, id, ~equal=Id.equal) ? Some(v) : None
      | Unlabeled(_) => None,
    entries,
  );

/* The value of the entry whose label has the id */
let value_at_label = (id: Id.t, entries: list(t('e))): option('e) =>
  List.find_map(
    ~f=
      fun
      | Grammar.Labeled(_, l, v) =>
        List.mem(IdTagged.ids(l), id, ~equal=Id.equal) ? Some(v) : None
      | Unlabeled(_) => None,
    entries,
  );

/* The entries with their values replaced, in order */
let with_values = (entries: list(t('e1)), vs: list('e2)): list(t('e2)) =>
  List.map2_exn(entries, vs, ~f=(entry, v) => map(_ => v, entry));

/* Only entries known to have no label can be positional arguments. */
let unlabeled_value = (entry: t('e)): option('e) =>
  switch (label_status(entry)) {
  | NoLabel => Some(value(entry))
  | Named(_)
  | UnknownLabel => None
  };

/* Inference may label a plain entry, but never overwrites a written label,
   including a hole or an explicit non-label. */
let with_inferred_label = (field, entry) =>
  switch (inferred_label(field, entry)) {
  | Some(l) => labeled_with(l, value(entry))
  | None => entry
  };

/* Keep whole entries: an unknown label is not an absent label. */
let extension = (left: list(t('e)), right: list(t('e))): list(t('e)) => {
  let keyed = entry => (known_label_name(entry), entry);
  LabeledTuple.extension(
    List.map(left, ~f=keyed),
    List.map(right, ~f=keyed),
  )
  |> List.map(~f=snd);
};

let extension_may_collide =
    (~label_unknown, left: list(t('e)), right: list(t('e))): bool => {
  let labels = entries => {
    names: List.filter_map(entries, ~f=known_label_name),
    a_hole: List.exists(entries, ~f=label_unknown),
  };
  let has_name = labels => is_one_of(() => labels.names);
  let (left, right) = (labels(left), labels(right));
  may_share_label(
    ~has_name1=has_name(left),
    left,
    ~has_name2=has_name(right),
    right,
  );
};
