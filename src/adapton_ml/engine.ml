(* The engine: named cells and thunks in a demanded computation graph (DCG), repaired after an edit by change
   propagation, as adapton-rs's (src/lib.rs) and Fumola's.

   A program puts values into named cells and suspends computations as named thunks. Forcing a thunk runs it and
   records what it read (cells it gets, thunks it forces) as edges of the graph. Changing a cell marks the edges that
   read it (signal); forcing again repairs: it walks the thunk's trace in order (Algorithm 1 of Hammer et al.,
   "Incremental computation with names", OOPSLA 2015), reruns only the thunks whose inputs really changed, and reuses
   every other result.

   Two modes, as adapton-rs's. Performance mode, the default, is Fumola's: for each name the newest node only, a
   replaced thunk's trace removed with it, no history. History mode (ADAPTON_HISTORY=1, or [set_mode History]) is
   Fumola's default mode: a replaced thunk's trace stays, every top-level edge and allocation stays, a name used for
   two things within one evaluation fails (Nominal Adapton's double use), and the engine keeps a [History.t]: every
   event, node version and edge, with Fumola's meta-times, node ids and edge ids, logged at the moments Fumola's
   graphical engine logs them, so that the same program logs the same history here as in Fumola and in adapton-rs, up
   to how values and thunk bodies print.

   Values are any OCaml data. Equality, which decides whether a value changed, is OCaml's structural [compare], which
   stops early at physically equal parts; a value that holds a closure is equal only to one holding the same closure.
   A thunk is a function and its argument (as in adapton-rs: a put must compare the thunk it puts with the one under
   its name, and OCaml closures cannot be compared): the same thunk is the same function, physically, applied to an
   equal argument. Top-level functions are static, so passing a top-level function keeps a thunk's identity across
   puts; a closure made afresh never matches, and its thunk reruns on every put (correct, but no reuse).

   The graph is mutable hash tables keyed by symbol and by edge id; [scratch] copies them (in time linear in the
   graph) and puts them back. Everything is single-threaded, as Fumola's is. *)

module SM = Map.Make (Symbol)
module IM = Map.Make (Int)
module IS = Set.Make (Int)

type value = Obj.t

(* equal values: physically, or by structural comparison (which stops early at physically equal parts); a closure
   compared with a different one is a different value *)
let same_value (a : value) (b : value) = a == b || (try compare a b = 0 with Invalid_argument _ -> false)

(* a thunk's body: its function and argument, kept apart so that two bodies can be compared *)
type body = { f : Obj.t; arg : Obj.t; run : unit -> value }

let same_body a b = a.f == b.f && same_value a.arg b.arg

type alloc = A_cell of value | A_thunk of body * Symbol.t option

type action =
  | Get of value * Proj.t  (** a cell read, with the value seen, projected (Proj: the empty path for all of it) *)
  | Force of value option * Proj.t
      (** a thunk forced, with the result seen, projected ([None] while the force is under way) *)
  | Put of alloc  (** an allocation: a put under this name, with what it put *)

type edge = {
  source : Symbol.t option;  (** the thunk whose trace this edge is in; [None] for the top level *)
  source_meta : int;  (** (history) the meta-time of that thunk's version (0 for the top level) *)
  target : Symbol.t;
  target_meta : int;  (** (history) the meta-time of the access; for an allocation, of the version it made *)
  action : action;
  meta_times : int * int;  (** (history) when it began and ended: equal, but for a completed force *)
  signaled : bool;  (** marked by a change upstream; cleared when a repair finds the value seen still holds *)
}

type thunk_node = {
  body : body;
  space : Symbol.t option;
  result : value option;
  result_meta : int;  (** (history) the meta-time the result was made at *)
  trace : int array;
}

type node = N_cell of value | N_thunk of thunk_node

type frame = {
  node : Symbol.t;
  version : int;  (** (history) the meta-time of the version being evaluated *)
  meta_begin : int;  (** (history) the meta-time the evaluation began at *)
  ftrace : int list;  (** newest first *)
  saved_space : Symbol.t option;
}

(** The engine's mode. [Performance] is the default; [History] when the environment says ADAPTON_HISTORY=1. *)
type mode = Performance | History

let mode = ref (if Sys.getenv_opt "ADAPTON_HISTORY" = Some "1" then History else Performance)

type engine = {
  next_edge : int;
  stack : frame list;
  space : Symbol.t option;
  meta : int;  (** the meta-time *)
  history_on : bool;  (** fixed at [reset] *)
  versions : int SM.t;  (** (history) each name's newest version, by its meta-time *)
  h_events : (int * History.event) list;  (** (history) newest first *)
  h_nodes : (int * History.node_id * History.node) list;
  h_edges : (int * int * History.edge) list;
}

(** The first edge's id, as Fumola's. *)
let first_edge_id = 1001

let fresh () =
  {
    next_edge = first_edge_id;
    stack = [];
    space = None;
    meta = 0;
    history_on = !mode = History;
    versions = SM.empty;
    h_events = [];
    h_nodes = [];
    h_edges = [];
  }

let e = ref (fresh ())

(* ---- the graph: mutable hash tables, keyed by symbol (nodes, each node's readers, the top level's newest edge to
   each) and by edge id (edges). [scratch] copies them. *)

module ST = Hashtbl.Make (struct
  type t = Symbol.t

  let equal = Symbol.equal
  let hash = Symbol.hash
end)

module IT = Hashtbl.Make (struct
  type t = int

  let equal = Int.equal
  let hash = Hashtbl.hash
end)

type graph = {
  nodes : node ST.t;
  edges : edge IT.t;
  readers : IS.t ST.t;  (** every edge that reads a node, in the order made *)
  top_edges : int ST.t;  (** (performance mode) the top level's newest edge to each target *)
}

let fresh_graph () = { nodes = ST.create 4096; edges = IT.create 8192; readers = ST.create 4096; top_edges = ST.create 256 }
let g = ref (fresh_graph ())
let node_find id = ST.find_opt !g.nodes id
let node_set id n = ST.replace !g.nodes id n
let edge_find id = IT.find_opt !g.edges id
let edge_set id x = IT.replace !g.edges id x
let edge_del id = IT.remove !g.edges id
let readers_get t = match ST.find_opt !g.readers t with Some s -> s | None -> IS.empty
let readers_put t s = ST.replace !g.readers t s
let top_find t = ST.find_opt !g.top_edges t
let top_set t id = ST.replace !g.top_edges t id

(** What the engine has done since [reset_stats]: counts that measure a repair. *)
type stats = {
  mutable puts : int;  (** cells and thunks put (matched or not) *)
  mutable gets : int;  (** cell reads *)
  mutable forces : int;  (** thunk forces *)
  mutable misses : int;  (** thunk bodies run because the thunk had no result (Fumola's [forceBeginCacheMiss]) *)
  mutable reevaluations : int;  (** thunk bodies run because a repair found an input changed *)
  mutable reuses : int;  (** forces answered from a cached result, every input unchanged *)
}

let st = { puts = 0; gets = 0; forces = 0; misses = 0; reevaluations = 0; reuses = 0 }
let stats () = { st with puts = st.puts }

let reset_stats () =
  st.puts <- 0; st.gets <- 0; st.forces <- 0; st.misses <- 0; st.reevaluations <- 0; st.reuses <- 0

let log_on = Sys.getenv_opt "ADAPTON_LOG" = Some "1"
let fail fmt = Printf.ksprintf failwith ("adapton_ml: " ^^ fmt)

(** Start the engine afresh: no nodes, no edges, no history (Fumola: [A.reset()]). Statistics are kept. *)
let reset () =
  e := fresh ();
  g := fresh_graph ()

(** Choose the mode, and start the engine afresh in it ([reset]). *)
let set_mode m =
  mode := m;
  reset ()

(** Whether the engine keeps a history. *)
let history_mode () = !e.history_on

(** The history so far (empty in performance mode), in order. *)
let history () : History.t =
  { events = Stdlib.List.rev !e.h_events; nodes = Stdlib.List.rev !e.h_nodes; edges = Stdlib.List.rev !e.h_edges }

(* ---- the history (each a no-op in performance mode) *)

let ev event = if !e.history_on then e := { !e with h_events = (!e.meta, event) :: !e.h_events }
let version name = match SM.find_opt name !e.versions with Some v -> v | None -> 0
let node_id name : History.node_id = { space = Some name; meta_time = version name }
let show_body b = History.show b.arg
let body_of name = match node_find name with Some (N_thunk t) -> show_body t.body | _ -> ""

let proj_text = function [] -> None | p -> Some (Proj.to_string ~show:History.show p)

let edge_record (x : edge) : History.edge =
  let action : History.action =
    match x.action with
    | Get (v, p) -> A_get (History.show v, proj_text p)
    | Force (None, p) -> A_force_begin (body_of x.target, proj_text p)
    | Force (Some v, p) -> A_force (body_of x.target, History.show v, proj_text p)
    | Put (A_cell v) -> A_put (History.show v)
    | Put (A_thunk (b, _)) -> A_put (show_body b)
  in
  {
    source = { space = x.source; meta_time = x.source_meta };
    target = { space = Some x.target; meta_time = x.target_meta };
    action;
    meta_times = x.meta_times;
    signaled = x.signaled;
  }

let log_edge id =
  if !e.history_on then
    match edge_find id with
    | Some x -> e := { !e with h_edges = (!e.meta, id, edge_record x) :: !e.h_edges }
    | None -> ()

let log_node name ver =
  if !e.history_on then
    let node : History.node option =
      match node_find name with
      | Some (N_cell v) -> Some (Non_thunk (History.show v))
      | Some (N_thunk t) ->
          Some
            (Thunk
               {
                 body = show_body t.body;
                 trace = Array.to_list t.trace;
                 space = t.space;
                 result = Option.map (fun r -> (t.result_meta, History.show r)) t.result;
               })
      | None -> None
    in
    match node with
    | Some n -> e := { !e with h_nodes = (!e.meta, { History.space = Some name; meta_time = ver }, n) :: !e.h_nodes }
    | None -> ()

(* ---- the graph *)

let resolve name = match !e.space with None -> name | Some space -> Symbol.call space name

(* an edge out of the live graph (its readers' index too); a RemoveEdge event *)
let remove_edge id =
  match edge_find id with
  | None -> ()
  | Some edge ->
      readers_put edge.target (IS.remove id (readers_get edge.target));
      edge_del id;
      ev (History.Remove_edge id)

(* a new edge from the running thunk (or the top level) to [target], recorded in the history as made *)
let new_edge ?meta_begin target target_meta action =
  let g = !e in
  let id = g.next_edge in
  let source, source_meta =
    match g.stack with f :: _ -> (Some f.node, f.version) | [] -> (None, 0)
  in
  (match g.stack with
  | f :: rest -> e := { g with stack = { f with ftrace = id :: f.ftrace } :: rest }
  | [] when g.history_on -> () (* history mode keeps every top-level edge, as Fumola's does *)
  | [] ->
      (* (performance mode) the top level's newest edge to each target replaces the earlier ones *)
      (match top_find target with Some old -> remove_edge old | None -> ());
      top_set target id);
  let meta_times = ((match meta_begin with Some m -> m | None -> !e.meta), !e.meta) in
  e := { !e with next_edge = id + 1 };
  readers_put target (IS.add id (readers_get target));
  edge_set id { source; source_meta; target; target_meta; action; meta_times; signaled = false };
  log_edge id;
  id

let alloc_of = function N_cell v -> A_cell v | N_thunk t -> A_thunk (t.body, t.space)

let alloc_same a n =
  match (a, n) with
  | A_cell x, N_cell y -> same_value x y
  | A_thunk (b, s), N_thunk t -> Option.equal Symbol.equal s t.space && same_body b t.body
  | _ -> false

let edge_signaled id = match edge_find id with Some x -> x.signaled | None -> false

(* whether the thunk under [id] has a signaled edge in its trace *)
let thunk_dirty id =
  match node_find id with
  | Some (N_thunk t) -> Array.exists (edge_signaled) t.trace
  | _ -> false

(* an edge's status set, with an EdgeSignaled or EdgeAligned event and the edge as it now stands *)
let set_signaled id b =
  match edge_find id with
  | Some x ->
      edge_set id { x with signaled = b };
      ev (if b then History.Edge_signaled id else History.Edge_aligned id);
      log_edge id
  | None -> ()

(* Signaling, as Fumola's and adapton-rs's: nothing unless the node has a reader that could be marked (a get, a
   force, or a thunk's allocation); else, between SignalingBegin and SignalingEnd, from the node a put changed, mark
   each reader edge that is not already marked and whose recorded action is misaligned with the new contents, then go
   on through each marked edge's source. A Get is misaligned only when the value it saw differs from the new one; a
   Force always is; an allocation by a thunk when what it allocated is not what the name holds now (Nominal Adapton's
   dirtied allocation edges). A projected Get compares only the part it projects (Proj): the projection is applied to the
   new value. Past the first hop only forces are followed. An edge already marked stops the walk. *)
let signal target (fresh : value option) (from : History.node_id) =
  let observed =
    IS.exists
      (fun id ->
        match edge_find id with
        | Some { action = Get _ | Force _; _ } -> true
        | Some { action = Put _; source; _ } -> source <> None
        | None -> false)
      (readers_get target)
  in
  if observed then begin
    ev (History.Signaling_begin from);
    let now = node_find target in
    let work = Stack.create () in
    Stack.push (target, false) work;
    while not (Stack.is_empty work) do
      let t, forces_only = Stack.pop work in
      IS.iter
        (fun id ->
          match edge_find id with
          | Some edge when not edge.signaled ->
              let misaligned =
                match edge.action with
                | Get (seen, p) ->
                    (not forces_only)
                    && (match Option.bind fresh (Proj.apply p) with None -> true | Some n -> not (same_value seen n))
                | Force _ -> true
                | Put a ->
                    (not forces_only) && edge.source <> None
                    && (match now with Some n -> not (alloc_same a n) | None -> false)
              in
              if misaligned then begin
                set_signaled id true;
                if log_on then
                  Printf.eprintf "signal edge %d -> %s from %s\n" id (Symbol.to_string t)
                    (match edge.source with Some s -> Symbol.to_string s | None -> "top");
                match edge.source with Some src -> Stack.push (src, true) work | None -> ()
              end
          | _ -> ())
        (readers_get t)
    done;
    ev (History.Signaling_end from)
  end

(* (history mode) Nominal Adapton's double use of one name, asked at the put, as Fumola's check_double_use: a thunk
   whose body is still running (that version of it) holds an allocation edge to this name recording something else.
   Then one evaluation has used the name for two different things. Fails, naming the put and the thunk. *)
let check_double_use id node =
  match !e.stack with
  | [] -> () (* an editor's put *)
  | top :: _ ->
      IS.iter
        (fun eid ->
          match edge_find eid with
          | Some { action = Put a; source = Some src; source_meta; _ }
            when (not (alloc_same a node))
                 && Stdlib.List.exists (fun f -> Symbol.equal f.node src && f.version = source_meta) !e.stack ->
              fail "double use of `%s`: `%s`, still running, allocated something else under it (edge %d); now `%s` puts another"
                (Symbol.to_string id) (Symbol.to_string src) eid (Symbol.to_string top.node)
          | _ -> ())
        (readers_get id)

(* Put [node] under [id], as Fumola's put_pointer: the meta-time ticks; if the same is there already (a matched put),
   only an allocation edge; else a new version (the old thunk's trace leaves the graph with it in performance mode, and
   stays, as Fumola's history keeps it, in history mode), its AddNode event and allocation edge, and its readers
   signaled. A poke is the same with no allocation edge, and a PokeNode event for its version. *)
let put_node ?(poke = false) id node =
  e := { !e with meta = !e.meta + 1 };
  let g = !e in
  let records_alloc = (not poke) && (g.history_on || g.stack <> []) in
  let existed, same =
    match node_find id with
    | None -> (false, false)
    | Some old ->
        let same =
          match (old, node) with
          | N_cell a, N_cell b -> same_value a b
          | N_thunk a, N_thunk b -> Option.equal Symbol.equal a.space b.space && same_body a.body b.body
          | _ -> false
        in
        if (not same) && g.history_on then check_double_use id node;
        (if (not same) && not g.history_on then match old with N_thunk t -> Array.iter remove_edge t.trace | N_cell _ -> ());
        (true, same)
  in
  if log_on then
    Printf.eprintf "put %s: %s\n" (Symbol.to_string id) (if same then "same, kept" else if existed then "replaced" else "new");
  if same then begin
    if records_alloc then ev (History.Add_edge (new_edge id (version id) (Put (alloc_of node))))
  end
  else begin
    node_set id node;
    let m = !e.meta in
    if !e.history_on then e := { !e with versions = SM.add id m !e.versions };
    log_node id m;
    let nid : History.node_id = { space = Some id; meta_time = m } in
    if poke then ev (History.Poke_node nid)
    else begin
      ev (History.Add_node nid);
      if records_alloc then ev (History.Add_edge (new_edge id m (Put (alloc_of node))))
    end;
    if existed then signal id (match node with N_cell v -> Some v | N_thunk _ -> None) nid
  end

(* ---- handles *)

(** A named cell holding an ['a] (Fumola: a pointer to a value, made by [name := value]). *)
type 'a cell = { cell_name : Symbol.t }

(** A named thunk returning an ['a] (Fumola: a pointer to a thunk, made by [name := thunk { .. }]). *)
type 'a thunk = { thunk_name : Symbol.t }

let cell_name c = c.cell_name
let thunk_name t = t.thunk_name

(** The cell named [name] alone, in no space (Fumola: [A.pointer(symbol)]), as counters are named. *)
let cell_at (name : Symbol.t) : 'a cell = { cell_name = name }

(* ---- the API *)

(** [cell name v]: put [v] in the cell named [name] in the current space (Fumola: [name := v]). If the cell already
    holds an equal value nothing changes; otherwise it is overwritten, and everything that read it is marked. *)
let cell (name : Symbol.t) (v : 'a) : 'a cell =
  let id = resolve name in
  put_node id (N_cell (Obj.repr v));
  st.puts <- st.puts + 1;
  { cell_name = id }

(** [put c v]: a new value in a cell through its handle (Fumola: [c := v] with [c] a pointer). *)
let put (c : 'a cell) (v : 'a) =
  put_node c.cell_name (N_cell (Obj.repr v));
  st.puts <- st.puts + 1

(** [get_at c p]: [p] of what the cell holds, as [E[get c]] for the projection [E] (Proj): the edge depends on that
    part alone, so a put that leaves it unchanged signals nothing through this edge. Read it at the part's type. *)
let get_at (c : 'a cell) (p : Proj.t) : 'b =
  e := { !e with meta = !e.meta + 1 };
  let v =
    match node_find c.cell_name with
    | Some (N_cell v) -> v
    | Some (N_thunk _) -> fail "get of `%s`, a thunk; force it" (Symbol.to_string c.cell_name)
    | None -> fail "get of `%s`, which no cell is named" (Symbol.to_string c.cell_name)
  in
  let part =
    match Proj.apply p v with
    | Some x -> x
    | None -> fail "get of `%s`: no part %s" (Symbol.to_string c.cell_name) (Proj.to_string ~show:History.show p)
  in
  ev (History.Add_edge (new_edge c.cell_name !e.meta (Get (part, p))));
  st.gets <- st.gets + 1;
  Obj.obj part

(** [get c]: read a cell (Fumola: [@c]), recording the read as an edge of the current thunk (or of the top level). *)
let get (c : 'a cell) : 'a = get_at c Proj.none

(** [thunk name f arg]: put a thunk named [name] in the current space (Fumola: [name := thunk { body }]); forcing it
    runs [f arg] within this space. If the name already holds a thunk with the same function and an equal argument,
    that thunk is kept, with its result; otherwise it is replaced, and everything that forced it is marked. *)
let thunk (name : Symbol.t) (f : 'a -> 'b) (arg : 'a) : 'b thunk =
  let id = resolve name in
  let body = { f = Obj.repr f; arg = Obj.repr arg; run = (fun () -> Obj.repr (f arg)) } in
  put_node id (N_thunk { body; space = !e.space; result = None; result_meta = 0; trace = [||] });
  st.puts <- st.puts + 1;
  { thunk_name = id }

let thunk_node id =
  match node_find id with
  | Some (N_thunk t) -> t
  | Some (N_cell _) -> fail "force of `%s`, a cell; get it" (Symbol.to_string id)
  | None -> fail "force of `%s`, which no thunk is named" (Symbol.to_string id)

let any_signaled trace = Array.exists (edge_signaled) trace

(* Force the thunk named [id]: by a new edge from the running thunk (or the top level), or, for a repair checking one
   of its edges, by that edge ([repairing]), as Fumola's force_begin. The meta-time ticks. A cached result whose trace
   holds no signaled edge is the answer (ForceBegin with its meta-time, then ForceEnd); one whose trace does is repaired
   first (RepairBegin); no result, the thunk is evaluated (ForceBegin as a miss). *)
let rec force_named ?repairing ?(proj = Proj.none) id : value =
  e := { !e with meta = !e.meta + 1 };
  let t = thunk_node id in
  let m = !e.meta in
  match t.result with
  | Some r ->
      (* (as Fumola's: the edge of a force that finds a result is made with no AddEdge event) *)
      let eid =
        match repairing with
        | Some x -> x
        | None -> new_edge id m (Force ((match Proj.apply proj r with Some x -> Some x | None -> Some r), proj))
      in
      ev (History.Force_begin (eid, Some t.result_meta));
      if not (thunk_dirty id) then begin
        ev (History.Force_end eid);
        if log_on then Printf.eprintf "force %s: cached, clean\n" (Symbol.to_string id);
        st.reuses <- st.reuses + 1;
        r
      end
      else begin
        let nid = node_id id in
        ev (History.Repair_begin nid);
        repair id nid eid t.trace
      end
  | None ->
      let eid =
        match repairing with
        | Some x -> x
        | None ->
            let x = new_edge id m (Force (None, proj)) in
            ev (History.Add_edge x);
            x
      in
      ev (History.Force_begin (eid, None));
      if log_on then Printf.eprintf "force %s: fresh\n" (Symbol.to_string id);
      st.misses <- st.misses + 1;
      evaluate id eid

(* Algorithm 1's repair, as Fumola's repair_step and repair_resume: each signaled edge checked in order (a get or an
   allocation against what the name holds now; a force by forcing its target on the edge's behalf and comparing
   results, the target all clean) and, if it holds, aligned again (EdgeAligned). A walk overtaken by a re-allocation
   that signals an edge it already passed walks again (Nominal Adapton's all-clean-out). All aligned: the cached result
   stands (RepairEnd aligned, ForceEnd). One not: the old trace leaves the graph (RemoveEdge), the meta-time ticks, and
   a new version is evaluated (AddNode, RepairEnd re-evaluated) on the same demand edge. *)
and repair id (nid : History.node_id) demand trace : value =
  let n = Array.length trace in
  let rec walk i =
    i >= n
    ||
    let eid = trace.(i) in
    match edge_find eid with
    | None -> false
    | Some edge when not edge.signaled -> walk (i + 1)
    | Some edge ->
        let holds =
          match edge.action with
          | Put a -> ( match node_find edge.target with Some n -> alloc_same a n | None -> false)
          | Get (seen, p) -> (
              match node_find edge.target with
              | Some (N_cell now) -> (match Proj.apply p now with Some x -> same_value x seen | None -> false)
              | _ -> false)
          | Force (Some seen, p) ->
              (match node_find edge.target with Some (N_thunk _) -> true | _ -> false)
              &&
              let v = force_named ~repairing:eid edge.target in
              (match Proj.apply p v with Some x -> same_value x seen | None -> false)
              && not (thunk_dirty edge.target)
          | Force (None, _) -> false
        in
        holds
        && begin
             set_signaled eid false;
             walk (i + 1)
           end
  in
  let rec loop () = walk 0 && (if any_signaled trace then loop () else true) in
  if loop () then begin
    ev (History.Repair_end (nid, Aligned));
    ev (History.Force_end demand);
    if log_on then Printf.eprintf "force %s: cached, repaired\n" (Symbol.to_string id);
    st.reuses <- st.reuses + 1;
    match (thunk_node id).result with Some r -> r | None -> fail "a repaired thunk's result"
  end
  else begin
    Array.iter remove_edge trace;
    e := { !e with meta = !e.meta + 1 };
    let m = !e.meta in
    (match node_find id with
    | Some (N_thunk t) -> node_set id (N_thunk { t with trace = [||]; result = None })
    | _ -> ());
    if !e.history_on then e := { !e with versions = SM.add id m !e.versions };
    log_node id m;
    ev (History.Add_node { space = Some id; meta_time = m });
    ev (History.Repair_end (nid, Reevaluated));
    if log_on then Printf.eprintf "force %s: re-evaluated\n" (Symbol.to_string id);
    st.reevaluations <- st.reevaluations + 1;
    evaluate id demand
  end

(* Run a thunk's body, as Fumola's cache miss and force_end: its edges are its trace; at the end the meta-time ticks,
   the result is cached (the version logged again, with its result and trace), and the demand edge completed
   (ForceEnd; its action now the result, its meta-times the evaluation's, aligned, unless the thunk ends with a
   signaled edge in its trace -- then signaled: Nominal Adapton's all-clean-out; UpdateEdge). *)
and evaluate id demand : value =
  let t = thunk_node id in
  if Stdlib.List.exists (fun f -> Symbol.equal f.node id) !e.stack then fail "`%s` forces itself" (Symbol.to_string id);
  Array.iter remove_edge t.trace;
  let frame = { node = id; version = version id; meta_begin = !e.meta; ftrace = []; saved_space = !e.space } in
  e := { !e with stack = frame :: !e.stack; space = t.space };
  let v =
    try t.body.run ()
    with ex ->
      (match !e.stack with f :: rest -> e := { !e with stack = rest; space = f.saved_space } | [] -> ());
      raise ex
  in
  e := { !e with meta = !e.meta + 1 };
  let m = !e.meta in
  (match !e.stack with
  | f :: rest ->
      let trace = Array.of_list (Stdlib.List.rev f.ftrace) in
      (match node_find id with
      | Some (N_thunk t) -> node_set id (N_thunk { t with result = Some v; result_meta = m; trace })
      | _ -> ());
      e := { !e with stack = rest; space = f.saved_space };
      log_node id f.version;
      ev (History.Force_end demand);
      (match edge_find demand with
      | Some x ->
          edge_set demand
            {
              x with
              action =
                (match x.action with
                | Force (_, p) -> Force (Some (match Proj.apply p v with Some y -> y | None -> v), p)
                | a -> a);
              meta_times = (f.meta_begin, m);
              signaled = false;
            }
      | None -> ());
      if any_signaled trace then set_signaled demand true;
      ev (History.Update_edge demand);
      log_edge demand
  | [] -> fail "the stack");
  v

(** [force t]: a thunk's result (Fumola: [force t]), computed now, repaired, or reused, and the force recorded. *)
let force (t : 'a thunk) : 'a =
  let v = force_named t.thunk_name in
  st.forces <- st.forces + 1;
  Obj.obj v

(** [force_at t p]: [p] of the thunk's result, as [E[force t]] for the projection [E] (Proj): the result is computed,
    repaired or reused as by [force], but the edge depends on that part alone, so a repair that finds the part
    unchanged stops here. Read it at the part's type. *)
let force_at (t : 'a thunk) (p : Proj.t) : 'b =
  let v = force_named ~proj:p t.thunk_name in
  st.forces <- st.forces + 1;
  match Proj.apply p v with
  | Some x -> Obj.obj x
  | None -> fail "force of `%s`: no part %s" (Symbol.to_string t.thunk_name) (Proj.to_string ~show:History.show p)

(** [memo name f arg]: put a thunk and force it (Fumola: [force (name := thunk { body })]). *)
let memo name f arg = force (thunk name f arg)

(** [within_space s f]: run [f] with the current space extended by [s] (Fumola: [do within space s { .. }]): every
    name put inside is taken within it, [s(name)]. *)
let within_space (space : Symbol.t) (f : unit -> 'r) : 'r =
  let saved = !e.space in
  e := { !e with space = Some (match saved with None -> space | Some outer -> Symbol.call outer space) };
  match f () with
  | r ->
      e := { !e with space = saved };
      r
  | exception ex ->
      e := { !e with space = saved };
      raise ex

(** The current space (Fumola: [A.here()]). *)
let here () = !e.space

(** Read a cell without recording an edge (Fumola: [A.peek]). No meta-time passes and nothing is logged. *)
let peek (c : 'a cell) : 'a option =
  match node_find c.cell_name with Some (N_cell v) -> Some (Obj.obj v) | _ -> None

(** A thunk's cached result, if any, without forcing it or recording an edge. *)
let peek_thunk (t : 'a thunk) : 'a option =
  match node_find t.thunk_name with
  | Some (N_thunk { result = Some v; _ }) -> Some (Obj.obj v)
  | _ -> None

(** Write a cell without an allocation edge (Fumola: [A.poke]), as a counter is written: the meta-time ticks; a value
    equal to the one there changes nothing; else a new version (a PokeNode event in history mode), and the cell's
    readers signaled, as a put does. *)
let poke (c : 'a cell) (v : 'a) = put_node ~poke:true c.cell_name (N_cell (Obj.repr v))

(** [scratch f]: run [f], then put the graph back as it was (Fumola: [A.scratch]). The history's lists are persistent,
    and the graph's hash tables are copied first, in time linear in the graph. *)
let scratch (f : unit -> 'r) : 'r =
  let saved = !e in
  let gr = !g in
  let saved_graph =
    { nodes = ST.copy gr.nodes; edges = IT.copy gr.edges; readers = ST.copy gr.readers; top_edges = ST.copy gr.top_edges }
  in
  let restore () =
    e := saved;
    g := saved_graph
  in
  match f () with
  | r ->
      restore ();
      r
  | exception ex ->
      restore ();
      raise ex

(** The graph's size: (nodes, edges). *)
let graph_size () = (ST.length !g.nodes, IT.length !g.edges)
