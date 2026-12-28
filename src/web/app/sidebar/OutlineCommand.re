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
  | Rename
  | Cell
  | Zoom
  | Menu;
let commands = [Up, Down, In, Out, Copy, Remove, Choose, Rename, Cell, Zoom];
let label = (~overrides=[], cmd) =>
  switch (cmd) {
  | Up => ("k", "Move up")
  | Down => ("j", "Move down")
  | In => ("l", "Into module above")
  | Out => ("h", "Move out")
  | Copy => ("d", "Duplicate")
  | Remove => ("Delete", "Delete")
  | Choose => ("x", "Toggle selection")
  | Menu => ("m", "Row actions")
  | Cell => ("", "Open as cell")
  | Zoom => ("", "Zoom into module")
  | Rename => (
      Option.value(
        ShortcutAction.hotkey(~overrides, RenameSymbol),
        ~default="",
      ),
      ShortcutAction.label(RenameSymbol),
    )
  };

let of_key = (~overrides=[], key) => {
  /* A Mac's delete key reports Backspace, and Caps Lock gives capitals. */
  let key =
    switch (key) {
    | "Backspace" => "Delete"
    | _ => key
    };
  List.find([Menu, ...commands], ~f=c =>
    !String.is_empty(key)
    && String.Caseless.equal(fst(label(~overrides, c)), key)
  );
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
  | RenameAt(Id.t)
  | OpenCell(Id.t)
  | ZoomInto(Id.t)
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
  let single = action =>
    switch (ids) {
    | [id] => action(id)
    | []
    | [_, _, ..._] => Error("Choose a single row")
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
  | Rename => single(id => Ok(RenameAt(id)))
  | Cell => single(id => Ok(OpenCell(id)))
  | Zoom =>
    single(id =>
      switch (List.find(siblings, ~f=r => Id.equal(id, r.id))) {
      | Some({ body: Some(body), _ }) => Ok(ZoomInto(body))
      | _ => Error("Choose a module with a body")
      }
    )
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
  let last = () => {
    let tail = List.rev(siblings) |> List.take(_, List.length(ids));
    List.equal(Id.equal, ids, List.rev_map(tail, ~f=r => r.id));
  };
  switch (op, parent) {
  | (Move(Into(d)), Some(p)) when Id.equal(d, p) && last() =>
    Error(E.describe(AlreadyThere))
  | (Move(_) | Duplicate | Delete, _) =>
    switch (E.preview(~root, program, ids, op)) {
    | Ok(change) => Ok(change.focus)
    | Error(why) => Error(E.describe(why))
    }
  };
};
