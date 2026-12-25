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
};

/* How many ids were placed or removed so far: the work the budgets count
   (Test_PerfBudgets). */
let moved = ref(0);

let empty = (syntax: CachedSyntax.t): t => {
  term_data: syntax.term_data,
  measured: syntax.measured,
  pending: Id.Map.empty,
  places: Places.empty,
};

let move = (index: t, id: Id.t, ~change): t => {
  incr(moved);
  switch (TermData.extreme_measures(id, index.term_data, index.measured)) {
  | None => index
  | Some((origin, last)) => {
      ...index,
      places: change(index.places, (origin, last, id)),
    }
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

/* The index drawn last for each editor: its term data is its own, and goes
   with its index when the program changes. */
let drawn: PhysMemo.t(TermData.t, ref(t)) = PhysMemo.create();

let index_of = (~syntax: CachedSyntax.t, pending): t => {
  let last =
    PhysMemo.find_or_add(drawn, syntax.term_data, ~compute=() =>
      ref(empty(syntax))
    );
  let index =
    phys_equal(last^.measured, syntax.measured) ? last^ : empty(syntax);
  last := update(index, pending);
  last^;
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
  /* In the order of the text, so nothing below the rows shown is looked at.
     What waits above them is, but that is one comparison each. */
  let places =
    Places.to_sequence(index.places)
    |> Sequence.map(~f=fst)
    |> (
      switch (visible) {
      | None => Fun.id
      | Some((first, last)) => (
          places =>
            places
            |> Sequence.take_while(~f=((origin: Point.t, _, _)) =>
                 origin.row <= last
               )
            |> Sequence.filter(~f=((_, last: Point.t, _)) =>
                 last.row >= first
               )
        )
      }
    )
    |> Sequence.to_list;
  let is_active = ((origin, last, _)) =>
    switch (active) {
    | Some((o, l, _)) => Point.equals(o, origin) && Point.equals(l, last)
    | None => false
    };
  let id_of = ((_, _, id)) => id;
  {
    inactive:
      places
      |> List.filter(~f=place => !is_active(place))
      |> List.map(~f=id_of),
    active:
      active
      |> Option.filter(~f=_ => List.exists(~f=is_active, places))
      |> Option.map(~f=id_of),
  };
};
