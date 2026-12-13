(* Lists of named cells (Fumola's collections/List.fumola, adapton-rs's src/list.rs): each element carries a symbol,
   and the cell holding the rest of the list after it is named by that symbol, so an edit in one place leaves every
   other cell's name, and so everything computed from the cells, unchanged. *)

open Engine

(** A list: empty, or an element, its symbol, and the cell holding the rest (Fumola: [List<X>]). *)
type 'x t = 'x list_cell option

and 'x list_cell = { element : 'x; symbol : Symbol.t; next : 'x t cell }

(** A list from [(symbol, element)] pairs (Fumola: [List.fromIter]): the cell after each element named by its symbol. *)
let of_array (items : (Symbol.t * 'x) array) : 'x t =
  let rest = ref None in
  for i = Array.length items - 1 downto 0 do
    let symbol, element = items.(i) in
    let next = cell symbol !rest in
    rest := Some { element; symbol; next }
  done;
  !rest

(** The number of elements, each cell read (Fumola: [List.size]). *)
let size (l : 'x t) =
  let rec go n = function None -> n | Some c -> go (n + 1) (get c.next) in
  go 0 l

(** A position in a list, for editing it in place (Fumola: [List.Edit.Editor]): the cell at the cursor, and the cells
    before it, the nearest first. *)
type 'x editor = { cursor : 'x t cell; previous : 'x t cell Stdlib.List.t }

let cursor c = { cursor = c; previous = [] }

(** One element on (Fumola: [List.Edit.next]); [None] at the end. *)
let next ed = Option.map (fun c -> { cursor = c.next; previous = ed.cursor :: ed.previous }) (get ed.cursor)

(** Replace the element at the cursor, keeping its symbol (Fumola: [List.Edit.replace]). *)
let replace ed element = Option.iter (fun c -> put ed.cursor (Some { c with element })) (get ed.cursor)

(** Remove the element at the cursor (Fumola: [List.Edit.remove]). *)
let remove ed = Option.iter (fun c -> put ed.cursor (get c.next)) (get ed.cursor)
