(* Named counters a library bumps as it works (Fumola's Counters): report 92's bench counts the elements sorted in leaf
   chunks and merged into output chunks.

   In performance mode a counter lives outside the graph, so counting changes nothing a computation depends on, and
   the bench can read it. In history mode a counter is what Fumola's is: a cell named by the counter alone (in no
   space), read with [Engine.peek] and written with [Engine.poke], each bump one poke, so it shows in the history (a
   PokeNode event and a node version) exactly where Fumola's does. *)

let table : (string, int) Hashtbl.t = Hashtbl.create 8
let graph_cell name : int Engine.cell = Engine.cell_at (Symbol.text name)

(** [add name n] (Fumola: [Counters.add]). *)
let add name n =
  if Engine.history_mode () then
    let c = graph_cell name in
    Engine.poke c (n + Option.value ~default:0 (Engine.peek c))
  else Hashtbl.replace table name (n + Option.value ~default:0 (Hashtbl.find_opt table name))

(** [inc name] (Fumola: [Counters.inc]). *)
let inc name = add name 1

let get name =
  if Engine.history_mode () then Option.value ~default:0 (Engine.peek (graph_cell name))
  else Option.value ~default:0 (Hashtbl.find_opt table name)

(** Every counter back to 0 (in history mode, [Engine.reset] clears them with the graph). *)
let clear () = Hashtbl.reset table
