open Util;
open Haz3lcore;

/* An id where it stands. Ordered by position, and at one position by id. */
module Place = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = (Point.t, Point.t, Id.t);
  include Comparator.Make({
    type nonrec t = t;
    let sexp_of_t = sexp_of_t;
    let compare = ((o1, l1, id1): t, (o2, l2, id2): t) =>
      switch (Point.compare(o1, o2)) {
      | 0 =>
        switch (Point.compare(l1, l2)) {
        | 0 => Id.compare(id1, id2)
        | c => c
        }
      | c => c
      };
  });
};
module Places = MapUtil.Make(Place);

/* The waiting code by position. Two batches of results differ by what the
   second one finished, and only that is changed here; it is placed anew when
   the syntax changes. */
type t = {
  term_data: TermData.t,
  measured: Measured.t,
  pending: Language.EvalWorklist.t,
  places: Places.t(unit),
  /* Under each row, the places that touch it: a long definition is found
     from any of its rows. */
  by_row: IntMap.t(Places.t(unit)),
};

/* How many ids were placed or removed so far: the work the budgets count
   (Test_PerfBudgets). */
let moved = ref(0);

let empty = (syntax: CachedSyntax.t): t => {
  term_data: syntax.term_data,
  measured: syntax.measured,
  pending: Id.Map.empty,
  places: Places.empty,
  by_row: IntMap.empty,
};

let move = (index: t, id: Id.t, ~change): t => {
  incr(moved);
  switch (TermData.extreme_measures(id, index.term_data, index.measured)) {
  | None => index
  | Some((origin, last)) =>
    let change = places => change(places, (origin, last, id));
    {
      ...index,
      places: change(index.places),
      by_row:
        List.range(origin.row, last.row, ~stop=`inclusive)
        |> List.fold_left(~init=index.by_row, ~f=(by_row, row) =>
             IntMap.update(
               row,
               places =>
                 Some(change(Option.value(places, ~default=Places.empty))),
               by_row,
             )
           ),
    };
  };
};

let update = (index: t, pending: Language.EvalWorklist.t): t =>
  Id.Map.symmetric_diff(index.pending, pending, ~data_equal=Unit.equal)
  |> Sequence.fold(~init=index, ~f=(index, (id, diff)) =>
       switch (diff) {
       | `Left(_) => move(index, id, ~change=Places.remove)
       | `Right(_) =>
         move(index, id, ~change=(places, place) =>
           Places.set(places, ~key=place, ~data=())
         )
       | `Unequal(_) => index
       }
     )
  |> (
    index => {
      ...index,
      pending,
    }
  );

/* The index of the editor drawn last. A page with several cells makes it
   again for each. */
let last: ref(option(t)) = ref(None);

let index_of = (~syntax: CachedSyntax.t, pending): t => {
  let index =
    switch (last^) {
    | Some(index)
        when
          phys_equal(index.term_data, syntax.term_data)
          && phys_equal(index.measured, syntax.measured) => index
    | Some(_)
    | None => empty(syntax)
    };
  let index = update(index, pending);
  last := Some(index);
  index;
};

type to_draw = {
  inactive: list(Id.t),
  active: option(Id.t),
};

let to_draw =
    (
      ~syntax: CachedSyntax.t,
      ~visible: option((int, int)),
      ~show_active: bool,
      pending: Language.EvalWorklist.t,
    )
    : to_draw => {
  let index = index_of(~syntax, pending);
  let active =
    show_active ? Places.min_elt(index.places) |> Option.map(~f=fst) : None;
  let places =
    switch (visible) {
    | None => index.places
    | Some((first, last)) =>
      List.range(first, last, ~stop=`inclusive)
      |> List.filter_map(~f=row => IntMap.find_opt(row, index.by_row))
      |> List.fold_left(
           ~init=Places.empty,
           ~f=Places.merge_skewed(~combine=(~key as _, (), ()) => ()),
         )
    };
  let is_active = ((origin, last, _)) =>
    switch (active) {
    | Some((o, l, _)) => Point.equals(o, origin) && Point.equals(l, last)
    | None => false
    };
  let id_of = ((_, _, id)) => id;
  {
    inactive:
      Places.keys(places)
      |> List.filter(~f=place => !is_active(place))
      |> List.map(~f=id_of),
    active:
      active
      |> Option.filter(~f=place => Places.mem(places, place))
      |> Option.map(~f=id_of),
  };
};
