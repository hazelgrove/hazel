open Util;
open Poly;

/* Which form a token belongs to is chosen when it is typed, by what is before
 * it and around it (Form.Expansion.typed). An edit elsewhere can change that:
 * a `;` typed before the second `let` of `{ let x = 1 let y = 2 }` makes an item
 * of it, which has no `in`. So after an edit the same function is asked again,
 * and where its answer is another than before the edit, the form is chosen
 * again.
 *
 * Only there: code can have forms that typing does not make, as the item of
 * `{ 1; let x = 1 in x }` has when it is loaded. An edit beside it must not take
 * its `in` from it. */

let forms_chosen = ref(0);

type place = Form.Expansion.place;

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

/* The places of the tiles whose form was chosen, by id, added to `acc` */
let rec places = (place: place, acc, seg: Segment.t): Id.Map.t(place) =>
  List.fold(seg, ~init=(acc, place), ~f=((acc, place), p) =>
    (
      (
        switch (Option.bind(Piece.is_tile(p), ~f=choosing_token)) {
        | Some(_) => Id.Map.set(acc, ~key=Piece.id(p), ~data=place)
        | None => acc
        }
      )
      |> places_inside(_, p),
      Segment.place_after(place, p),
    )
  )
  |> fst
and places_inside = (acc, p: Piece.t): Id.Map.t(place) =>
  switch (Piece.is_tile(p)) {
  | None => acc
  | Some(t) =>
    List.foldi(t.children, ~init=acc, ~f=(i, acc) =>
      places(Segment.place_inside(t, i), acc)
    )
  };

/* The form for `t` at `place`, if it is another than before the edit. What is
 * new was typed, but maybe before the rest of what was. */
let chosen = (~before, place, t: Tile.t): option((Form.t, Sort.t)) => {
  open OptUtil.Syntax;
  let* token = choosing_token(t);
  let (sort, label, _) = Form.Expansion.typed(place, token);
  let is_answer = place => {
    let (_, label', _) = Form.Expansion.typed(place, token);
    label' == label;
  };
  label == Tile.label(t)
  || Option.exists(Id.Map.find(Lazy.force(before), t.id), ~f=is_answer)
    ? None : Some(Form.classify_label(sort, label));
};

/* `t` as the form, with those of its delimiters that are the form's too. The
 * others, and what is before them, are set free: they are what they would be on
 * their own, until another form takes them. */
let with_choice = (t: Tile.t, (form, sort)): Segment.t => {
  incr(forms_chosen);
  let is_kept = i =>
    List.nth(Form.label_of(form), i) == Some(Tile.token(t, i));
  let (shards, free) = List.split_while(t.shards, ~f=is_kept);
  let (children, rest) = List.split_n(t.children, List.length(shards) - 1);
  let kept = {
    ...t,
    shards,
    children,
  };
  let on_its_own = i =>
    Piece.mk_tile(Form.classify_label(Exp, [Tile.token(t, i)]), []);
  [
    Piece.Tile(Segment.with_form(kept, form, sort)),
    ...List.map2_exn(rest, free, ~f=(child, i) => child @ [on_its_own(i)])
       |> List.concat,
  ];
};

/* `seg` with its forms chosen again, or None if none are. From left to right,
 * as each decides what is after it, and then inside. A form can wait for less
 * or more than before, so others around it find their delimiters now: the `>`
 * of `f @< {let x : Int; let x : Int} >`, when the second `let` waited for an
 * `=`. */
let rec choose = (~before, place: place, seg: Segment.t): option(Segment.t) => {
  let rec first = (at, pre, rest: Segment.t): option(Segment.t) =>
    switch (rest) {
    | [] => None
    | [p, ...rest] =>
      let choice = t =>
        chosen(~before, at, t) |> Option.map(~f=with_choice(t));
      switch (Option.bind(Piece.is_tile(p), ~f=choice)) {
      | Some(t) => Some(List.rev_append(pre, t @ rest))
      | None => first(Segment.place_after(at, p), [p, ...pre], rest)
      };
    };
  let inside = (p: Piece.t): option(Piece.t) => {
    open OptUtil.Syntax;
    let* t = Piece.is_tile(p);
    let chosen =
      List.mapi(t.children, ~f=i =>
        choose(~before, Segment.place_inside(t, i))
      );
    let children =
      List.map2_exn(chosen, t.children, ~f=(c, was) =>
        Option.value(c, ~default=was)
      );
    List.exists(chosen, ~f=Option.is_some)
      ? Some(
          Piece.Tile({
            ...t,
            children,
          }),
        )
      : None;
  };
  let changed =
    switch (first(place, [], seg)) {
    | Some(seg) => Some(seg)
    | None =>
      let chosen = List.map(seg, ~f=inside);
      List.exists(chosen, ~f=Option.is_some)
        ? Some(
            List.map2_exn(chosen, seg, ~f=(p, was) =>
              Option.value(p, ~default=was)
            ),
          )
        : None;
    };
  Option.map(
    changed,
    ~f=changed => {
      let settled =
        Segment.presplit_orphans(changed)
        |> Segment.rescan
        |> Segment.reassemble(~since=Edited(seg))
        |> Segment.remold(_, place.parent);
      choose(~before, place, settled) |> Option.value(~default=settled);
    },
  );
};

/* What is only suggested is no code yet. */
let code = (z: Zipper.t): Segment.t =>
  Zipper.unselect_and_zip(
    switch (z.selection.mode) {
    | Normal => z
    | Buffer(_) => {
        ...z,
        selection: Selection.empty,
      }
    },
  );

let after_edit =
    (~copied: Segment.t=[], ~was: Zipper.t, ~root, z: Zipper.t): Zipper.t => {
  let top: place = {
    local: root,
    parent: root,
    in_case: lazy(false),
  };
  let before =
    lazy(
      List.fold(
        copied,
        ~init=places(top, Id.Map.empty, code(was)),
        ~f=places_inside,
      )
    );
  switch (z.selection.mode) {
  | Buffer(_) => z
  | Normal =>
    switch (choose(~before, top, code(z))) {
    | None => z
    | Some(seg) =>
      let concave = Nib.Shape.concave();
      CaretPreserving.transform(z, _ =>
        Segment.regrout((concave, concave), seg)
      );
    }
  };
};
