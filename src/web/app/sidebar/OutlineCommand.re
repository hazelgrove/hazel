open Haz3lcore;
open Outline;
module E = EntryEdit;

type t =
  | Up
  | Down
  | In
  | Out
  | Copy
  | Remove
  | Choose
  | Menu;
let commands = [Up, Down, In, Out, Copy, Remove, Choose];
let label =
  fun
  | Up => ("k", "Move up")
  | Down => ("j", "Move down")
  | In => ("l", "Into module above")
  | Out => ("h", "Move out")
  | Copy => ("d", "Duplicate")
  | Remove => ("Delete", "Delete")
  | Choose => ("x", "Toggle selection")
  | Menu => ("m", "Row actions");

let of_key = key => {
  /* A Mac's delete key reports Backspace, and Caps Lock gives capitals. */
  let key =
    switch (key) {
    | "Backspace" => "Delete"
    | _ when String.length(key) == 1 => String.lowercase(key)
    | _ => key /* named browser keys */
    };
  List.find([Menu, ...commands], ~f=c => String.equal(fst(label(c)), key));
};

type block = {
  parent: option(Id.t),
  siblings: Outline.t,
};
let block = (~entries, ~paths, id) =>
  switch (List.rev(EntryPath.of_piece(paths, id))) {
  | [_, p, ..._] => {
      parent: Some(p.id),
      siblings: p.children,
    }
  | [_] => {
      parent: None,
      siblings: entries,
    }
  | [] => {
      parent: None,
      siblings: [],
    }
  };

let choose = (~range, ~anchor, ~selected, { siblings, _ }, id) => {
  let ids =
    List.filter_map(siblings, ~f=e =>
      Poly.equal(e.kind, Result) ? None : Some(e.id)
    );
  let index = x =>
    List.findi(ids, ~f=(_, k) => Id.equal(x, k)) |> Option.map(~f=fst);
  switch (index(id), Option.bind(anchor, ~f=index)) {
  | (None, _) => selected
  | (Some(j), Some(i)) when range =>
    List.sub(ids, ~pos=min(i, j), ~len=Int.abs(i - j) + 1)
  | (Some(_), _) when range => [id]
  | (Some(_), _) =>
    let selected = Id.Set.of_list(selected);
    List.filter(ids, ~f=x =>
      !Bool.equal(Id.equal(x, id), Id.Set.mem(selected, x))
    );
  };
};

type action =
  | Select
  | Show
  | Edit(E.op);
let resolve = ({ siblings, parent }, ids, cmd) => {
  /* Scan from the outer edge, even for choices with gaps. Children
     never count as places, whether their parent is folded or open. */
  let adjacent = rows => {
    let ids = Id.Set.of_list(ids);
    let rec go = (prev, rs) =>
      switch (rs) {
      | [] => None
      | [r, ..._] when Id.Set.mem(ids, r.id) => prev
      | [r, ...rest] =>
        go(Poly.equal(r.kind, Result) ? prev : Some(r), rest)
      };
    go(None, rows);
  };
  let move = place => Ok(Edit(E.Move(place)));
  switch (cmd) {
  | Up =>
    switch (adjacent(siblings)) {
    | Some(r) => move(Before(r.id))
    | None => Error("Already at the top")
    }
  | Down =>
    switch (adjacent(List.rev(siblings))) {
    | Some(r) => move(After(r.id))
    | None => Error("Already at the bottom")
    }
  | In =>
    switch (adjacent(siblings)) {
    | Some({ kind: Module, id, _ }) => move(Into(id))
    | None
    | Some(_) => Error("No module immediately above")
    }
  | Out =>
    switch (parent) {
    | Some(id) => move(After(id))
    | None => Error("Already at the top level")
    }
  | Copy => Ok(Edit(Duplicate))
  | Remove => Ok(Edit(Delete))
  | Choose => Ok(Select)
  | Menu => Ok(Show)
  };
};

let landing = (~module_, ~result, ~fraction, id) =>
  if (module_ && Float.(fraction > 0.25 && fraction < 0.75)) {
    ("into", E.Into(id));
  } else if (result || Float.(fraction < 0.5)) {
    ("before", E.Before(id));
  } else {
    ("after", E.After(id));
  };

/* A drop onto the parent means append. The last siblings are already
   there, even if reindenting them would change the whitespace. */
let check = (~root, ~program, { siblings, parent }, ids, op: E.op) => {
  switch (op, parent) {
  | (Move(Into(d)), Some(p))
      when
        Id.equal(d, p)
        && List.equal(
             Id.equal,
             ids,
             List.map(
               List.drop(
                 siblings,
                 List.length(siblings) - List.length(ids),
               ),
               ~f=r =>
               r.id
             ),
           ) =>
    Error(E.describe(AlreadyThere))
  | (Move(_) | Duplicate | Delete, _) =>
    switch (E.apply(~root, program, ids, op)) {
    | Ok(_) => Ok(Edit(op))
    | Error(why) => Error(E.describe(why))
    }
  };
};
