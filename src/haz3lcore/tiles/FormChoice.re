open Util;
open Poly;

let forms_chosen = ref(0);

type place = Form.Expansion.place;

/* What a tile was: where, what form, and which of its delimiters */
type was = {
  place: Lazy.t(place),
  label: FormLabel.t,
  shards: list(int),
};
/* The tiles by id: those before the edit, and those that it left to settle */
type before = {
  was: Lazy.t(Id.Map.t(was)),
  edited: Lazy.t(Id.Map.t(was)),
};

/* The token of `t` that its form was chosen by, if there are others to choose.
 * A form that typing never makes is nobody's choice: `[e / x]` in a derivation
 * is no list, whatever it has lost. */
let choosing_token = (t: Tile.t): option(Token.t) => {
  let token = Tile.token(t, Tile.l_shard(t));
  Tile.has_end(Left, t)
  && List.mem(
       Form.Expansion.choices(token),
       Tile.label(t),
       ~equal=Poly.equal,
     )
    ? Some(token) : None;
};

/* Each tile that has its first token, by id, added to `acc` */
let rec tiles = (start: place, acc, seg: Segment.t): Id.Map.t(was) =>
  List.fold(seg, ~init=(acc, []), ~f=((acc, pre), p) =>
    (
      switch (p) {
      | Piece.Tile(t) =>
        let place = lazy(Segment.place_after(start, pre));
        let was = {
          place,
          label: Tile.label(t),
          shards: t.shards,
        };
        List.foldi(
          t.children,
          ~init=
            Tile.has_end(Left, t)
              ? Id.Map.set(acc, ~key=t.id, ~data=was) : acc,
          ~f=(i, acc) =>
          tiles(Segment.place_inside(Lazy.force(place), t, i), acc)
        );
      | Grout(_)
      | Secondary(_)
      | Projector(_) => acc
      },
      [p, ...pre],
    )
  )
  |> fst;

/* The form for `t` at `place`, inside `parent`, if it is another than before.
 * Only then: code can have forms that typing does not make, as the item of
 * `{ 1; let x = 1 in x }` has when it is loaded. An edit beside it must not take
 * its `in` from it, and nor must pasting it all: what is new inside something
 * new was where the edit put it. A form that a tile did not have before, but got
 * here before all was settled, is no reason to stay. */
let chosen =
    (~before, ~parent: option(Tile.t), place: place, t: Tile.t)
    : option((Form.t, Sort.t)) => {
  open OptUtil.Syntax;
  let* token = choosing_token(t);
  let label_at = place => {
    let (sort, label, _) = Form.Expansion.typed(place, token);
    (label, sort);
  };
  let (label, sort) = label_at(place);
  let is_as_it_was = () => {
    let was = (t: Tile.t) => Id.Map.find(Lazy.force(before.was), t.id);
    let is_new = t => Option.is_none(was(t));
    let was =
      is_new(t) && Option.exists(parent, ~f=is_new)
        ? Id.Map.find(Lazy.force(before.edited), t.id) : was(t);
    Option.exists(was, ~f=was =>
      was.label == Tile.label(t)
      && fst(label_at(Lazy.force(was.place))) == label
    );
  };
  label == Tile.label(t) || is_as_it_was()
    ? None : Some(Form.classify_label(sort, label));
};

/* `t` with its first delimiters, as far as `is_kept`. The others, and what is
 * before them, are set free: they are what they would be on their own, until
 * another form takes them. */
let free_others = (t: Tile.t, ~is_kept: int => bool): (Tile.t, Segment.t) => {
  let (shards, free) = List.split_while(t.shards, ~f=is_kept);
  let (children, rest) = List.split_n(t.children, List.length(shards) - 1);
  let on_its_own = i =>
    Piece.mk_tile(Form.classify_label(Exp, [Tile.token(t, i)]), []);
  (
    {
      ...t,
      shards,
      children,
    },
    List.map2_exn(rest, free, ~f=(child, i) => child @ [on_its_own(i)])
    |> List.concat,
  );
};

/* `t` as the form, with those of its delimiters that are the form's too */
let as_form = (t: Tile.t, (form, sort)): Segment.t => {
  incr(forms_chosen);
  let is_kept = i =>
    List.nth(Form.label_of(form), i) == Some(Tile.token(t, i));
  let (t, freed) = free_others(t, ~is_kept);
  [Piece.Tile(Segment.with_form(t, form, sort)), ...freed];
};

/* `seg` with an id of its own for each part of a form that is elsewhere than its
 * beginning, where that is another form now: the `in` of a `let` that has got
 * into a bracket and is a module's there. It is nobody's, as if the form had
 * been deleted. */
let part_strays = (start: place, seg: Segment.t): Segment.t => {
  let whole = tiles(start, Id.Map.empty, seg);
  let is_stray = (t: Tile.t) =>
    !Tile.has_end(Left, t)
    && Option.exists(Id.Map.find(whole, t.id), ~f=({ label, _ }) =>
         label != Tile.label(t)
       );
  Segment.map_deep(
    List.map(
      ~f=
        fun
        | Piece.Tile(t) when is_stray(t) =>
          Piece.Tile({
            ...t,
            id: Id.mk(),
          })
        | p => p,
    ),
    seg,
  );
};

/* `seg` with those delimiters free that joined a form of its own since the edit.
 * They did while the forms were others: the `=` of the `let` joined the `module`
 * in `{module M : {type t = Int}; let x = 1}`, where the first `}` was typed last,
 * as the `let` was a signature's until then. */
let free_joined = (~before, seg: Segment.t): Segment.t =>
  List.concat_map(
    seg,
    ~f=p => {
      let edited =
        Piece.is_tile(p)
        |> Option.filter(~f=Tile.has_end(Left))
        |> Option.bind(~f=(t: Tile.t) =>
             Id.Map.find(Lazy.force(before.edited), t.id)
             |> Option.map(~f=({ shards, _ }) => (t, shards))
           );
      switch (edited) {
      | None => [p]
      | Some((t, shards)) =>
        let (t, freed) =
          free_others(t, ~is_kept=i => List.mem(shards, i, ~equal=Int.equal));
        [Piece.Tile(t), ...freed];
      };
    },
  );

/* The forms of `seg` itself, from left to right, as each decides what is after
 * it. So once one has changed, what follows is molded as far as the next that is
 * to be chosen. None if none has. */
let choose_here = (~before, ~parent, start: place, seg: Segment.t) => {
  let is_choice = (p: Piece.t) =>
    Option.bind(Piece.is_tile(p), ~f=choosing_token) |> Option.is_some;
  let rec go = (~changed, pre, seg: Segment.t): option(Segment.t) =>
    switch (seg) {
    | [] => changed ? Some(List.rev(pre)) : None
    | [p, ...seg] =>
      let choice = {
        open OptUtil.Syntax;
        let* t = Piece.is_tile(p);
        let+ form =
          chosen(~before, ~parent, Segment.place_after(start, pre), t);
        as_form(t, form);
      };
      let changed = changed || Option.is_some(choice);
      let (between, seg) = List.split_while(seg, ~f=p => !is_choice(p));
      let next = Option.value(choice, ~default=[p]) @ between;
      let next =
        changed
          ? Segment.remold_after(List.rev(pre), next, start.local) : next;
      go(~changed, List.rev_append(next, pre), seg);
    };
  go(~changed=false, [], seg);
};

/* Those of `seg`, and then those inside. A form can wait for less or more than
 * before, so others around it find their delimiters now: the `>` of
 * `f @< {let x : Int; let x : Int} >`, when the second `let` waited for an `=`.
 * That can change what comes next, so all is asked again until nothing does. */
let rec choose =
        (~before, ~parent=?, start: place, seg: Segment.t): option(Segment.t) => {
  let if_any = (chosen, was) =>
    List.exists(chosen, ~f=Option.is_some)
      ? Some(
          List.map2_exn(chosen, was, ~f=(c, was) =>
            Option.value(c, ~default=was)
          ),
        )
      : None;
  let inside = (pre, p: Piece.t): option(Piece.t) => {
    open OptUtil.Syntax;
    let* t = Piece.is_tile(p);
    let place = lazy(Segment.place_after(start, pre));
    let+ children =
      List.mapi(t.children, ~f=(i, child) =>
        choose(
          ~before,
          ~parent=t,
          Segment.place_inside(Lazy.force(place), t, i),
          child,
        )
      )
      |> if_any(_, t.children);
    Piece.Tile({
      ...t,
      children,
    });
  };
  let chosen =
    switch (choose_here(~before, ~parent, start, seg)) {
    | Some(seg) => Some(seg)
    | None =>
      List.folding_map(seg, ~init=[], ~f=(pre, p) =>
        ([p, ...pre], inside(pre, p))
      )
      |> if_any(_, seg)
    };
  Option.map(
    chosen,
    ~f=chosen => {
      let settled =
        part_strays(start, chosen)
        |> free_joined(~before)
        |> Segment.presplit_orphans
        |> Segment.rescan
        |> Segment.reassemble
        |> Segment.settle(~was=seg, _, start.local);
      choose(~before, ~parent?, start, settled)
      |> Option.value(~default=settled);
    },
  );
};

let again = (~was, ~edited, ~root, seg) => {
  let top: place = {
    local: root,
    around: lazy([root]),
    in_case: lazy(false),
  };
  let before = {
    was: lazy(tiles(top, Id.Map.empty, was)),
    edited: lazy(tiles(top, Id.Map.empty, edited)),
  };
  choose(~before, top, seg);
};
