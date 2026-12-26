(* The engine: named cells and thunks in a demanded computation graph (DCG), repaired after an edit by change
   propagation, as adapton-rs's (src/lib.rs) and Fumola's.

   A program puts values into named cells and suspends computations as named thunks. Forcing a thunk runs it and
   records what it read (cells it gets, thunks it forces) as edges of the graph. Changing a cell marks the edges that
   read it (signal); forcing again repairs: it walks the thunk's trace in order (Algorithm 1 of Hammer et al.,
   "Incremental computation with names", OOPSLA 2015), reruns only the thunks whose inputs really changed, and reuses
   every other result.

   Two modes, as adapton-rs's, and a third, Timing, that is Performance with nothing counted (see [mode]).
   Performance mode, the default, is Fumola's: for each name the newest node only, a replaced thunk's trace removed
   with it, no history. History mode (ADAPTON_HISTORY=1, or [set_mode History]) is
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

   The graph is a mutable hash table from names to slots, and the slots, edges and traces point at one another, as
   Jane Street's Incremental's nodes do: a name is looked up in the table once, to find its slot, and from there an
   edge reaches its target's slot, a slot its readers, and a thunk its trace, all by pointer. No edge is looked up by
   its id. [scratch] runs on a copy of the graph (made in time linear in it). Everything is single-threaded, as
   Fumola's is. *)

module SM = Map.Make (Symbol)

type value = Obj.t

(* equal values: physically, or by structural comparison (which stops early at physically equal parts); a closure
   compared with a different one is a different value *)
let same_value (a : value) (b : value) = a == b || (try compare a b = 0 with Invalid_argument _ -> false)

(* a thunk's body: its function and argument, kept apart so that two bodies can be compared *)
type body = { f : Obj.t; arg : Obj.t }

(* (run as [f arg] at the force, no closure made at each put to hold the call) *)
let run (b : body) : value = (Obj.obj b.f : Obj.t -> Obj.t) b.arg

let same_body a b = a.f == b.f && same_value a.arg b.arg

(* an edge of the graph: a get, a force or an allocation by a thunk (its source) or the top level *)
type edge = {
  id : int;  (** its id, as Fumola numbers edges (from [first_edge_id]) *)
  source : slot;  (** the thunk whose trace this edge is in; [nowhere] for the top level *)
  target : slot;
  mutable action : action;
  mutable hist : hist;  (** (history) its meta-times; in performance mode [no_hist], shared by every edge *)
  mutable signaled : bool;  (** marked by a change upstream; cleared when a repair finds the value seen still holds *)
  mutable live : bool;  (** in the graph; false once removed (a RemoveEdge event) *)
}

(* (each with no wrapper block: no [Some] around a force's result, and an allocation's node is the node put) *)
and action =
  | Get of value * Proj.t  (** a cell read, with the value seen, projected (Proj: the empty path for all of it) *)
  | Forced of value * Proj.t  (** a thunk forced, with the result seen, projected *)
  | Forcing of Proj.t  (** a thunk's force under way *)
  | Put of node  (** an allocation: a put under this name, with what it put (its body and space, for a thunk) *)

(* (history) what only history mode logs of an edge: kept apart, so that an edge in performance mode is 8 words *)
and hist = {
  source_meta : int;  (** the meta-time of its source thunk's version (0 for the top level) *)
  target_meta : int;  (** the meta-time of the access; for an allocation, of the version it made *)
  mutable meta_times : int * int;  (** when it began and ended: equal, but for a completed force *)
}

(* a name's place in the graph: what it holds now, and every live edge that reads it, in the order made (ids
   ascending) *)
and slot = {
  name : Symbol.t;
  mutable node : node;  (** [N_none] only before the first put (no option: no [Some] allocated at each put) *)
  mutable readers : edge array;  (** [readers.(0 .. nreaders - 1)], some of them removed ([dead] of them) *)
  mutable nreaders : int;
  mutable active : bool;  (** evaluating this slot, including across replacement of its node *)
  mutable dead : int;
}

(* (its result and trace set in place when it is evaluated, not a copy of the record made) *)
and thunk_node = {
  body : body;
  space : Symbol.t option;
  mutable result : value option;
  mutable result_meta : int;  (** (history) the meta-time the result was made at *)
  mutable trace : edge array;
}

and node = N_cell of value | N_thunk of thunk_node | N_none  (** (a slot's before its first put) *)

type frame = {
  node : slot;
  version : int;  (** (history) the meta-time of the version being evaluated *)
  meta_begin : int;  (** (history) the meta-time the evaluation began at *)
  fstart : int;  (** where its edges begin in [trace_buf]: they are [trace_buf.(fstart .. trace_len - 1)] *)
  saved_space : Symbol.t option;
  old : edge array;  (** (performance mode) its previous trace, its edges pending reuse *)
  mutable opos : int;  (** the next of [old] to try *)
}

(** The engine's mode. [Performance] is the default; [History] when the environment says ADAPTON_HISTORY=1.
    - [Timing]: for timing alone: no history, and no counts either (the statistics stay at zero), so a time measured
      in it includes no counting.
    - [Performance]: no history; the statistics counted (puts, gets, forces, misses, re-evaluations, reuses).
    - [History]: the statistics and the whole history, for the standard. *)
type mode = Timing | Performance | History

let mode = ref (if Sys.getenv_opt "ADAPTON_HISTORY" = Some "1" then History else Performance)

(* whether the statistics are counted: in every mode but Timing (a plain global, read at each count) *)
let counting = ref true

(* (mutable, so that a meta-time tick or a new edge allocates nothing: Incremental's state is a record of mutable fields
   too; [scratch] copies it) *)
type engine = {
  mutable next_edge : int;
  mutable stack : frame list;
  mutable space : Symbol.t option;
  mutable meta : int;  (** the meta-time *)
  history_on : bool;  (** fixed at [reset] *)
  mutable versions : int SM.t;  (** (history) each name's newest version, by its meta-time *)
  mutable baselines : (int * (History.node_id * string * value option) SM.t) SM.t;
  mutable checkpoints : History.checkpoint list;
  mutable h_events : (int * History.event) list;  (** (history) newest first *)
  mutable h_nodes : (int * History.node_id * History.node) list;
  mutable h_edges : (int * int * History.edge) list;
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
    baselines = SM.empty; checkpoints = [];
    h_events = [];
    h_nodes = [];
    h_edges = [];
  }

let e = ref (fresh ())

(* ---- the graph: one mutable hash table from names to slots. [scratch] copies it. *)

(* the top level, as an edge's source; and the table's empty entries *)
let nowhere = { name = Symbol.text "(top level)"; node = N_none; readers = [||]; nreaders = 0; active = false; dead = 0 }
let no_hist = { source_meta = 0; target_meta = 0; meta_times = (0, 0) }

(* (performance mode) the mark of an edge out of the graph but pending reuse: one of the previous trace of a thunk now
   re-evaluating. Kept in its target's readers (not live), it is taken up again, as it is, if the new evaluation reads
   the same target at the same point; else it ends removed. *)
let pending_hist = { source_meta = 0; target_meta = 0; meta_times = (0, 0) }

(* The table from names to slots: open addressing with linear probing, each entry's hash in an int array beside the
   slots, so that a probe compares ints in one array and follows a pointer only on a match (a name and its slot are
   compared physically first). Slots are never removed; the table doubles at half full. *)
module ST = struct
  let blank = nowhere

  type t = { mutable hs : int array; mutable ss : slot array; mutable count : int }

  let create n =
    let cap = ref 16 in
    while !cap < 2 * n do cap := 2 * !cap done;
    { hs = Array.make !cap (-1); ss = Array.make !cap blank; count = 0 }

  let length t = t.count

  (* (the probes as closed functions of their arguments: a local closure would be allocated at every lookup) *)
  let rec probe hs ss mask h (id : Symbol.t) i =
    let x = Array.unsafe_get hs i in
    if x = h then
      let s = Array.unsafe_get ss i in
      if s.name == id || Symbol.equal s.name id then s else probe hs ss mask h id ((i + 1) land mask)
    else if x = -1 then blank
    else probe hs ss mask h id ((i + 1) land mask)

  (* the slot named [id], or [blank] when there is none: no option and no exception, so a lookup allocates nothing
     and, compiled to JavaScript, a name's first put throws nothing *)
  let find t (id : Symbol.t) =
    let h = Symbol.hash id and hs = t.hs in
    let mask = Array.length hs - 1 in
    probe hs t.ss mask h id (h land mask)

  let rec free hs mask i = if Array.unsafe_get hs i = -1 then i else free hs mask ((i + 1) land mask)

  let rec insert hs ss (s : slot) =
    let h = Symbol.hash s.name in
    let i = free hs (Array.length hs - 1) (h land (Array.length hs - 1)) in
    hs.(i) <- h;
    ss.(i) <- s

  (* (a name not in the table already) *)
  and add t (s : slot) =
    if 2 * (t.count + 1) > Array.length t.hs then begin
      let cap = 2 * Array.length t.hs in
      let hs = Array.make cap (-1) and ss = Array.make cap blank in
      Array.iteri (fun i h -> if h <> -1 then insert hs ss t.ss.(i)) t.hs;
      t.hs <- hs;
      t.ss <- ss
    end;
    insert t.hs t.ss s;
    t.count <- t.count + 1

  let iter f t = Array.iteri (fun i h -> if h <> -1 then f t.ss.(i)) t.hs
end

type graph = {
  slots : ST.t;
  mutable nodes : int;  (** slots holding a node *)
  mutable edges : int;  (** live edges *)
}

let fresh_graph () = { slots = ST.create 4096; nodes = 0; edges = 0 }
let g = ref (fresh_graph ())

(* the slot named [id]; [nowhere], whose node is [N_none], when there is none *)
let slot_find id = ST.find !g.slots id

let slot_of id =
  let s = slot_find id in
  if s != nowhere then s
  else begin
    let s = { name = id; node = N_none; readers = [||]; nreaders = 0; active = false; dead = 0 } in
    ST.add !g.slots s;
    s
  end

(* The running thunks' edges so far, as a stack: each frame's edges from its [fstart] to the top, the innermost
   frame's last. A thunk's trace is copied out of it when its evaluation ends (no list of edges built and reversed). *)
(* Empty buffer entries never retain an application edge. *)
let detached =
  {
    id = 0;
    source = nowhere;
    target = nowhere;
    action = Forcing [];
    hist = no_hist;
    signaled = false;
    live = false;
  }

let trace_buf : edge array ref = ref [||]
let trace_len = ref 0

(* Same LIFO order as Stack.push/pop. Only the initial slot admits non-force
   edges. Clear popped entries so the buffer cannot pin a discarded graph. *)
let signal_buf = ref [||]
let signal_len = ref 0

let push_signal s =
  let i = !signal_len in
  if i = Array.length !signal_buf then begin
    let a = Array.make (max 16 (2*i)) nowhere in
    Array.blit !signal_buf 0 a 0 i;
    signal_buf := a
  end;
  !signal_buf.(i) <- s;
  signal_len := i + 1

let trace_push (x : edge) =
  if !trace_len = Array.length !trace_buf then begin
    let a = Array.make (max 64 (2 * !trace_len)) detached in
    Array.blit !trace_buf 0 a 0 !trace_len;
    trace_buf := a
  end;
  !trace_buf.(!trace_len) <- x;
  incr trace_len

let clear_trace start =
  Array.fill !trace_buf start (!trace_len - start) detached;
  trace_len := start

(* the edges from [start] up, as a trace, popped *)
let trace_pop start =
  let t = Array.sub !trace_buf start (!trace_len - start) in
  clear_trace start;
  t

(* Reuse the old array only if each access reclaimed exactly the same edge.
   A skipped or substituted read still takes the full cleanup path. *)
let rec identical_edges old start i =
  i = Array.length old ||
  (old.(i) == !trace_buf.(start + i) && identical_edges old start (i + 1))

let finish_trace f =
  let n = !trace_len - f.fstart in
  if n = Array.length f.old && f.opos = n && identical_edges f.old f.fstart 0 then begin
    clear_trace f.fstart;
    f.old
  end else trace_pop f.fstart

let node_find id = match (slot_find id).node with N_none -> None | n -> Some n

let node_set (s : slot) n =
  (match s.node with N_none -> !g.nodes <- !g.nodes + 1 | _ -> ());
  s.node <- n

let readers_add (s : slot) (x : edge) =
  if s.nreaders = Array.length s.readers then begin
    let a = Array.make (max 2 (2 * s.nreaders)) x in
    Array.blit s.readers 0 a 0 s.nreaders;
    s.readers <- a
  end;
  s.readers.(s.nreaders) <- x;
  s.nreaders <- s.nreaders + 1

(* the live readers, in the order made *)
let readers_iter f (s : slot) =
  let a = s.readers in
  for i = 0 to s.nreaders - 1 do
    let x = a.(i) in
    if x.live then f x
  done

let rec reader_from f a n i =
  i < n && ((a.(i).live && f a.(i)) || reader_from f a n (i + 1))

let readers_exists f (s : slot) = reader_from f s.readers s.nreaders 0

(* drop the removed readers once they are half (in order: what is left stays in the order made) *)
let readers_compact (s : slot) =
  let a = s.readers in
  let j = ref 0 in
  for i = 0 to s.nreaders - 1 do
    if a.(i).live || a.(i).hist == pending_hist then begin
      a.(!j) <- a.(i);
      incr j
    end
  done;
  if !j > 0 then Array.fill a !j (s.nreaders - !j) a.(0) else s.readers <- [||];
  s.nreaders <- !j;
  s.dead <- 0

(** What the engine has done since [reset_stats]: counts that measure a repair. *)
type stats = {
  mutable puts : int;  (** cells and thunks put (matched or not) *)
  mutable gets : int;  (** cell reads *)
  mutable forces : int;  (** thunk forces *)
  mutable misses : int;  (** thunk bodies run because the thunk had no result (Fumola's [forceBeginCacheMiss]) *)
  mutable reevaluations : int;  (** thunk bodies run because a repair found an input changed *)
  mutable edge_signals : int;
  mutable edge_alignments : int;
  mutable aligned_repairs : int;
  mutable repair_checks : int;
  mutable readers_scanned : int;
  mutable reuses : int;  (** forces answered from a cached result, every input unchanged *)
}

let st = { puts = 0; gets = 0; forces = 0; misses = 0; reevaluations = 0; reuses = 0;
  edge_signals = 0; edge_alignments = 0; aligned_repairs = 0; repair_checks = 0; readers_scanned = 0 }
let stats () = { st with puts = st.puts }

let reset_stats () =
  st.puts <- 0; st.gets <- 0; st.forces <- 0; st.misses <- 0; st.reevaluations <- 0; st.reuses <- 0;
  st.edge_signals <- 0; st.edge_alignments <- 0; st.aligned_repairs <- 0; st.repair_checks <- 0; st.readers_scanned <- 0

let log_on = Sys.getenv_opt "ADAPTON_LOG" = Some "1"
let fail fmt = Printf.ksprintf failwith ("adapton_ml: " ^^ fmt)

(** Start the engine afresh: no nodes, no edges, no history (Fumola: [A.reset()]). Statistics are kept. *)
let reset () =
  e := fresh ();
  g := fresh_graph ();
  trace_buf := [||];
  trace_len := 0

(** Choose the mode, and start the engine afresh in it ([reset]). *)
let set_mode m =
  mode := m;
  counting := m <> Timing;
  reset ()

(** Whether the engine keeps a history. *)
let history_mode () = !e.history_on

(** The history so far (empty in performance mode), in order. *)
let history () : History.t =
  { checkpoints = Stdlib.List.rev !e.checkpoints; events = Stdlib.List.rev !e.h_events; nodes = Stdlib.List.rev !e.h_nodes; edges = Stdlib.List.rev !e.h_edges }

(* ---- the history (each a no-op in performance mode) *)

(* Guard construction at call sites too. In OCaml the event argument is evaluated eagerly. *)
let ev event = if !e.history_on then !e.h_events <- (!e.meta, event) :: !e.h_events
let version name = match SM.find_opt name !e.versions with Some v -> v | None -> 0

(* ---- timed spans: where the clock starts and stops, part of the standard's histories *)

(** The clock the timed spans read, in seconds (the driver sets it: [Unix.gettimeofday], say). *)
let clock : (unit -> float) ref = ref Sys.time

(* the open spans, innermost first: each label, its start time and the counts at its start *)
let span_open : (string * float * int array) list ref = ref []
let span_done : (string * float) list ref = ref []

(* the counts so far, in the order a span's end logs them: puts, gets, forces, misses, re-evaluations, reuses *)
(* The six-field history format stays unchanged. *)
let count_vector () = [| st.puts; st.gets; st.forces; st.misses; st.reevaluations; st.reuses |]

(** Direct counters. readers_scanned is a local diagnostic in stats only. *)
let count_vector_v8 () =
  [| st.puts; st.gets; st.forces; st.misses; st.reevaluations; st.reuses;
     st.edge_signals; st.edge_alignments; st.aligned_repairs; st.repair_checks |]

(** A timed span begins (Fumola: [A.timeBegin]). In history mode, a [timeBegin] event at this place in the history,
    taking no meta-time, so that the standard holds where each span begins; in performance mode only the clock is
    read: the history is the abstract one this run could have logged. *)
let time_begin (label : string) =
  if !e.history_on then ev (History.Time_begin label);
  span_open := (label, !clock (), (if !counting then count_vector () else [||])) :: !span_open

(** The span named [label], the innermost open one, ends (Fumola: [A.timeEnd]). Its [timeEnd] event carries what
    the engine counted within the span (zeros in Timing mode, which counts nothing). *)
let time_end (label : string) =
  let t = !clock () in
  match !span_open with
  | (l, t0, c0) :: rest when l = label ->
      if !e.history_on then begin
        let c = count_vector () in
        ev (History.Time_end (label, Array.mapi (fun i x -> if Array.length c0 = 0 then x else x - c0.(i)) c))
      end;
      span_open := rest;
      span_done := (label, t -. t0) :: !span_done
  | _ -> failwith ("time_end " ^ label ^ ": not the innermost open span")

(** [timed label f]: [f ()] as a timed span. *)
let timed label f =
  time_begin label;
  let r = f () in
  time_end label;
  r

(** The spans ended since the last call, in order, each with its seconds; then forgotten. *)
let take_spans () =
  let d = Stdlib.List.rev !span_done in
  span_done := [];
  d
(* Shared only while history is disabled. *)
let no_id : History.node_id = { space = None; meta_time = 0 }
let node_id name : History.node_id = { space = Some name; meta_time = version name }
let show_body b = History.show b.arg
let body_of (s : slot) = match s.node with N_thunk t -> show_body t.body | _ -> ""
let proj_text = function [] -> None | p -> Some (Proj.to_string ~show:History.show p)
let source_name (x : edge) = if x.source == nowhere then None else Some x.source.name

let edge_record (x : edge) : History.edge =
  let action : History.action =
    match x.action with
    | Get (v, p) -> A_get (History.show v, proj_text p)
    | Forcing p -> A_force_begin (body_of x.target, proj_text p)
    | Forced (v, p) -> A_force (body_of x.target, History.show v, proj_text p)
    | Put (N_cell v) -> A_put (History.show v)
    | Put (N_thunk t) -> A_put (show_body t.body)
    | Put N_none -> A_put ""
  in
  {
    source = { space = source_name x; meta_time = x.hist.source_meta };
    target = { space = Some x.target.name; meta_time = x.hist.target_meta };
    action;
    meta_times = x.hist.meta_times;
    signaled = x.signaled;
  }

let log_edge (x : edge) = if !e.history_on && x.live then !e.h_edges <- (!e.meta, x.id, edge_record x) :: !e.h_edges

let log_node (s : slot) ver =
  if !e.history_on then
    let node : History.node option =
      match s.node with
      | N_cell v -> Some (Non_thunk (History.show v))
      | N_thunk t ->
          Some
            (Thunk
               {
                 body = show_body t.body;
                 trace = Array.to_list (Array.map (fun (x : edge) -> x.id) t.trace);
                 space = t.space;
                 result = Option.map (fun r -> (t.result_meta, History.show r)) t.result;
               })
      | N_none -> None
    in
    match node with
    | Some n -> !e.h_nodes <- (!e.meta, { History.space = Some s.name; meta_time = ver }, n) :: !e.h_nodes
    | None -> ()

(* ---- the graph *)

let resolve name = match !e.space with None -> name | Some space -> Symbol.call space name

(* what a removed edge's action becomes. A removed edge stays in its target's readers until they are compacted
   (and a slot with few readers never is): were it to keep its action, it would keep alive the value it saw or the
   node it put, a thunk's old argument, result and trace with it, though nothing reads a removed edge's action. *)
let gone = Forcing []

(* an edge out of the live graph (its target's readers too, lazily); a RemoveEdge event *)
let remove_edge (x : edge) =
  if x.live then begin
    x.live <- false;
    x.action <- gone;
    !g.edges <- !g.edges - 1;
    let t = x.target in
    t.dead <- t.dead + 1;
    if t.dead > 8 && 2 * t.dead > t.nreaders then readers_compact t;
    (if !e.history_on then ev (History.Remove_edge x.id))
  end
  else if x.hist == pending_hist then begin
    x.hist <- no_hist;
    x.action <- gone
  end

(* (performance mode) a live edge of a thunk about to re-evaluate made pending: out of the graph, but kept where it is
   in its target's readers *)
let pend (x : edge) =
  if x.live then begin
    x.live <- false;
    x.hist <- pending_hist;
    !g.edges <- !g.edges - 1;
    x.target.dead <- x.target.dead + 1
  end

(* the edges still pending at the end of an evaluation, removed *)
let unpend (old : edge array) =
  Array.iter
    (fun (x : edge) ->
      if x.hist == pending_hist then begin
        x.hist <- no_hist;
        x.action <- gone
      end)
    old

(* (performance mode) a pending edge of the running frame, taken up again by a new access to the same target: the
   next one, or the one after it (one access dropped) *)
let reusable (f : frame) (target : slot) =
  let n = Array.length f.old and i = f.opos in
  if i < n && f.old.(i).target == target && f.old.(i).hist == pending_hist then i
  else if i + 1 < n && f.old.(i + 1).target == target && f.old.(i + 1).hist == pending_hist then i + 1
  else -1

(* (performance mode) The top level reads as Incremental's observers do: a get or force there records no edge. Its
   edges could only be signaled, never repaired (no thunk holds them), and performance mode keeps no history to show
   them in. A force there runs on [detached], an edge in no trace and no slot's readers (not live: nothing updates
   it). History mode keeps every top-level edge, as Fumola's does. *)
let observing () = !e.stack = [] && not !e.history_on

(* a new edge from the running thunk (or, in history mode, the top level) to [target], recorded in the history as
   made *)
let rec new_edge ?meta_begin (target : slot) target_meta action =
  let en = !e in
  match en.stack with
  | f :: _ when f.opos < Array.length f.old ->
      let i = reusable f target in
      if i < 0 then fresh_edge ?meta_begin target target_meta action
      else begin
        let x = f.old.(i) in
        f.opos <- i + 1;
        x.live <- true;
        x.hist <- no_hist;
        x.action <- action;
        x.signaled <- false;
        !g.edges <- !g.edges + 1;
        target.dead <- max 0 (target.dead - 1);
        trace_push x;
        x
      end
  | _ -> fresh_edge ?meta_begin target target_meta action

and fresh_edge ?meta_begin (target : slot) target_meta action =
  let en = !e in
  let id = en.next_edge in
  en.next_edge <- id + 1;
  let source = match en.stack with f :: _ -> f.node | [] -> nowhere in
  let x =
    {
      id;
      source;
      target;
      action;
      hist =
        (if en.history_on then
           {
             source_meta = (match en.stack with f :: _ -> f.version | [] -> 0);
             target_meta;
             meta_times = ((match meta_begin with Some m -> m | None -> en.meta), en.meta);
           }
         else no_hist);
      signaled = false;
      live = true;
    }
  in
  (match en.stack with _ :: _ -> trace_push x | [] -> () (* (history mode: every top-level edge kept) *));
  !g.edges <- !g.edges + 1;
  readers_add target x;
  log_edge x;
  x

(* the same contents: equal values, or thunks of the same function, an equal argument and the same space *)
let alloc_same (a : node) (n : node) =
  match (a, n) with
  | N_cell x, N_cell y -> same_value x y
  | N_thunk a, N_thunk b -> Option.equal Symbol.equal a.space b.space && same_body a.body b.body
  | _ -> false

let edge_signaled (x : edge) = x.live && x.signaled
let rec signaled_from trace i =
  i < Array.length trace && (edge_signaled trace.(i) || signaled_from trace (i + 1))

let any_signaled trace = signaled_from trace 0

(* whether the thunk in slot [s] has a signaled edge in its trace *)
let thunk_dirty (s : slot) = match s.node with N_thunk t -> any_signaled t.trace | _ -> false

(* an edge's status set, with an EdgeSignaled or EdgeAligned event and the edge as it now stands *)
let set_signaled (x : edge) b =
  if x.live then begin
    if !counting && x.source != nowhere then (
      if b then st.edge_signals <- st.edge_signals + 1
      else st.edge_alignments <- st.edge_alignments + 1);
    x.signaled <- b;
    (if !e.history_on then ev (if b then History.Edge_signaled x.id else History.Edge_aligned x.id));
    log_edge x
  end

(* Signaling, as Fumola's and adapton-rs's: nothing unless the node has a reader that could be marked (a get, a
   force, or a thunk's allocation); else, between SignalingBegin and SignalingEnd, from the node a put changed, mark
   each reader edge that is not already marked and whose recorded action is misaligned with the new contents, then go
   on through each marked edge's source. A Get is misaligned only when the value it saw differs from the new one; a
   Force always is; an allocation by a thunk when what it allocated is not what the name holds now (Nominal Adapton's
   dirtied allocation edges). A projected Get compares only the part it projects (Proj): the projection is applied to the
   new value. Past the first hop only forces are followed. An edge already marked stops the walk. *)
let signal (target : slot) (fresh : value option) (from : History.node_id) =
  let observed =
    readers_exists
      (fun x -> match x.action with Get _ | Forced _ | Forcing _ -> true | Put _ -> x.source != nowhere)
      target
  in
  if observed then begin
    (if !e.history_on then ev (History.Signaling_begin from));
    let now = target.node in
    let base = !signal_len in
    let first = ref true in
    push_signal target;
    try
      while !signal_len > base do
        decr signal_len;
        let t = !signal_buf.(!signal_len) in
        !signal_buf.(!signal_len) <- nowhere;
        let forces_only = not !first in
        first := false;
        for i = 0 to t.nreaders - 1 do
          let edge = t.readers.(i) in
          if edge.live then begin
            if !counting then st.readers_scanned <- st.readers_scanned + 1;
            if not edge.signaled then begin
              let misaligned =
                match edge.action with
                | Get (seen, p) ->
                    (not forces_only)
                    &&
                    (match p with
                    | [] -> ( match fresh with None -> true | Some n -> not (same_value seen n))
                    | _ -> ( match Option.bind fresh (Proj.apply p) with None -> true | Some n -> not (same_value seen n)))
                | Forced _ | Forcing _ -> true
                | Put a ->
                    (not forces_only) && edge.source != nowhere
                    && (match now with N_none -> false | n -> not (alloc_same a n))
              in
              if misaligned then begin
                set_signaled edge true;
                if log_on then
                  Printf.eprintf "signal edge %d -> %s from %s\n" edge.id (Symbol.to_string t.name)
                    (if edge.source == nowhere then "top" else Symbol.to_string edge.source.name);
                if edge.source != nowhere then push_signal edge.source
              end
            end
          end
        done
      done;
      if !e.history_on then ev (History.Signaling_end from)
    with ex ->
      Array.fill !signal_buf base (!signal_len - base) nowhere;
      signal_len := base;
      raise ex
  end

(* (history mode) Nominal Adapton's double use of one name, asked at the put, as Fumola's check_double_use: a thunk
   whose body is still running (that version of it) holds an allocation edge to this name recording something else.
   Then one evaluation has used the name for two different things. Fails, naming the put and the thunk. *)
let check_double_use (s : slot) node =
  match !e.stack with
  | [] -> () (* an editor's put *)
  | top :: _ ->
      readers_iter
        (fun (x : edge) ->
          match x with
          | { action = Put a; source = src; hist = { source_meta; _ }; _ }
            when src != nowhere && (not (alloc_same a node))
                 && Stdlib.List.exists (fun f -> f.node == src && f.version = source_meta) !e.stack ->
              fail "double use of `%s`: `%s`, still running, allocated something else under it (edge %d); now `%s` puts another"
                (Symbol.to_string s.name) (Symbol.to_string src.name) x.id (Symbol.to_string top.node.name)
          | _ -> ())
        s

(* Put [node] under [id], as Fumola's put_pointer: the meta-time ticks; if the same is there already (a matched put),
   only an allocation edge; else a new version (the old thunk's trace leaves the graph with it in performance mode, and
   stays, as Fumola's history keeps it, in history mode), its AddNode event and allocation edge, and its readers
   signaled. A poke is the same with no allocation edge, and a PokeNode event for its version. *)
let put_node ?(poke = false) id node =
  let en = !e in
  en.meta <- en.meta + 1;
  let records_alloc = (not poke) && (en.history_on || en.stack <> []) in
  let s = slot_of id in
  let existed, same =
    match s.node with
    | N_none -> (false, false)
    | old ->
        let same = alloc_same old node in
        if (not same) && en.history_on then check_double_use s node;
        (if (not same) && not en.history_on then match old with N_thunk t -> Array.iter remove_edge t.trace | N_cell _ | N_none -> ());
        (true, same)
  in
  if log_on then
    Printf.eprintf "put %s: %s\n" (Symbol.to_string id) (if same then "same, kept" else if existed then "replaced" else "new");
  if same then begin
    if records_alloc then begin
      let edge = new_edge s (if en.history_on then version id else 0) (Put node) in
      if en.history_on then ev (History.Add_edge edge.id)
    end
  end
  else begin
    node_set s node;
    let m = !e.meta in
    if !e.history_on then !e.versions <- SM.add id m !e.versions;
    log_node s m;
    let nid = if en.history_on then History.{ space = Some id; meta_time = m } else no_id in
    if en.history_on then ev (if poke then History.Poke_node nid else History.Add_node nid);
    if records_alloc then begin
      let edge = new_edge s m (Put node) in
      if en.history_on then ev (History.Add_edge edge.id)
    end;
    if existed then signal s (match node with N_cell v -> Some v | N_thunk _ | N_none -> None) nid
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

(** The thunk named [name] alone, in no space (Fumola: [A.pointer(symbol)]), as a stream's end [(nilChunks)] is named. *)
let thunk_at (name : Symbol.t) : 'a thunk = { thunk_name = name }

(* ---- the API *)

(** [cell name v]: put [v] in the cell named [name] in the current space (Fumola: [name := v]). If the cell already
    holds an equal value nothing changes; otherwise it is overwritten, and everything that read it is marked. *)
let cell (name : Symbol.t) (v : 'a) : 'a cell =
  let id = resolve name in
  put_node id (N_cell (Obj.repr v));
  if !counting then st.puts <- st.puts + 1;
  { cell_name = id }

(** [put c v]: a new value in a cell through its handle (Fumola: [c := v] with [c] a pointer). *)
let put (c : 'a cell) (v : 'a) =
  put_node c.cell_name (N_cell (Obj.repr v));
  if !counting then st.puts <- st.puts + 1

(** [get_at c p]: [p] of what the cell holds, as [E[get c]] for the projection [E] (Proj): the edge depends on that
    part alone, so a put that leaves it unchanged signals nothing through this edge. Read it at the part's type. *)
let get_at (c : 'a cell) (p : Proj.t) : 'b =
  !e.meta <- !e.meta + 1;
  let s = slot_find c.cell_name in
  let v =
    match s.node with
    | N_cell v -> v
    | N_thunk _ -> fail "get of `%s`, a thunk; force it" (Symbol.to_string c.cell_name)
    | N_none -> fail "get of `%s`, which no cell is named" (Symbol.to_string c.cell_name)
  in
  let part =
    match p with
    | [] -> v
    | _ -> (
        match Proj.apply p v with
        | Some x -> x
        | None -> fail "get of `%s`: no part %s" (Symbol.to_string c.cell_name) (Proj.to_string ~show:History.show p))
  in
  if not (observing ()) then begin
    let x = new_edge s !e.meta (Get (part, p)) in
    (if !e.history_on then ev (History.Add_edge x.id))
  end;
  if !counting then st.gets <- st.gets + 1;
  Obj.obj part

(** [get c]: read a cell (Fumola: [@c]), recording the read as an edge of the current thunk (or of the top level). *)
let get (c : 'a cell) : 'a = get_at c Proj.none

(** [thunk name f arg]: put a thunk named [name] in the current space (Fumola: [name := thunk { body }]); forcing it
    runs [f arg] within this space. If the name already holds a thunk with the same function and an equal argument,
    that thunk is kept, with its result; otherwise it is replaced, and everything that forced it is marked. *)
let thunk (name : Symbol.t) (f : 'a -> 'b) (arg : 'a) : 'b thunk =
  let id = resolve name in
  let body = { f = Obj.repr f; arg = Obj.repr arg } in
  put_node id (N_thunk { body; space = !e.space; result = None; result_meta = 0; trace = [||] });
  if !counting then st.puts <- st.puts + 1;
  { thunk_name = id }

let thunk_of (s : slot) =
  match s.node with
  | N_thunk t -> t
  | N_cell _ -> fail "force of `%s`, a cell; get it" (Symbol.to_string s.name)
  | N_none -> fail "force of `%s`, which no thunk is named" (Symbol.to_string s.name)

(* Force the thunk in slot [s]: by a new edge from the running thunk (or the top level), or, for a repair checking
   one of its edges, by that edge ([repairing]), as Fumola's force_begin. The meta-time ticks. A cached result whose
   trace holds no signaled edge is the answer (ForceBegin with its meta-time, then ForceEnd); one whose trace does is
   repaired first (RepairBegin); no result, the thunk is evaluated (ForceBegin as a miss). *)
(* [detached] also marks a normal demand, avoiding a Some allocation per repair check. *)
let rec force_inner repairing proj (s : slot) (t : thunk_node) : value =
  !e.meta <- !e.meta + 1;
  let m = !e.meta in
  match t.result with
  | Some r ->
      (* (as Fumola's: the edge of a force that finds a result is made with no AddEdge event) *)
      let demand =
        if repairing != detached || observing () then repairing
        else
            let seen = match proj with [] -> r | _ -> ( match Proj.apply proj r with Some x -> x | None -> r) in
            new_edge s m (Forced (seen, proj))
      in
      (if !e.history_on then ev (History.Force_begin (demand.id, Some t.result_meta)));
      if not (any_signaled t.trace) then begin
        (if !e.history_on then ev (History.Force_end demand.id));
        if log_on then Printf.eprintf "force %s: cached, clean\n" (Symbol.to_string s.name);
        if !counting then st.reuses <- st.reuses + 1;
        r
      end
      else begin
        let nid = if !e.history_on then node_id s.name else no_id in
        (if !e.history_on then ev (History.Repair_begin nid));
        repair s nid demand t.trace
      end
  | None ->
      let demand =
        if repairing != detached || observing () then repairing
        else
            let x = new_edge s m (Forcing proj) in
            (if !e.history_on then ev (History.Add_edge x.id));
            x
      in
      (if !e.history_on then ev (History.Force_begin (demand.id, None)));
      if log_on then Printf.eprintf "force %s: fresh\n" (Symbol.to_string s.name);
      if !counting then st.misses <- st.misses + 1;
      evaluate s demand

(* Algorithm 1's repair, as Fumola's repair_step and repair_resume: each signaled edge checked in order (a get or an
   allocation against what the name holds now; a force by forcing its target on the edge's behalf and comparing
   results, the target all clean) and, if it holds, aligned again (EdgeAligned). A walk overtaken by a re-allocation
   that signals an edge it already passed walks again (Nominal Adapton's all-clean-out). All aligned: the cached result
   stands (RepairEnd aligned, ForceEnd). One not: the old trace leaves the graph (RemoveEdge), the meta-time ticks, and
   a new version is evaluated (AddNode, RepairEnd re-evaluated) on the same demand edge. *)
and repair_trace trace i =
  if i = Array.length trace then
    (* An allocation during a recursive repair may have signaled a prior edge. *)
    (not (any_signaled trace) || repair_trace trace 0)
  else
    let (edge : edge) = trace.(i) in
    if not edge.live then false
    else if not edge.signaled then repair_trace trace (i + 1)
    else
      let holds =
        if !counting then st.repair_checks <- st.repair_checks + 1;
        match edge.action with
        | Put a -> alloc_same a edge.target.node (* (false for [N_none]) *)
        | Get (seen, p) -> (
            match edge.target.node with
            | N_cell now -> (
                match p with
                | [] -> same_value now seen
                | _ -> ( match Proj.apply p now with Some x -> same_value x seen | None -> false))
            | _ -> false)
        | Forced (seen, p) -> (
            match edge.target.node with
            | N_thunk tt ->
                let v = force_inner edge [] edge.target tt in
                (match p with [] -> same_value v seen | _ -> ( match Proj.apply p v with Some x -> same_value x seen | None -> false))
                && not (thunk_dirty edge.target)
            | _ -> false)
        | Forcing _ -> false
      in
      holds
      && begin
           set_signaled edge false;
           repair_trace trace (i + 1)
         end

and repair (s : slot) (nid : History.node_id) (demand : edge) trace : value =
  if repair_trace trace 0 then begin
    if !counting then st.aligned_repairs <- st.aligned_repairs + 1;
    (if !e.history_on then ev (History.Repair_end (nid, Aligned)));
    (if !e.history_on then ev (History.Force_end demand.id));
    if log_on then Printf.eprintf "force %s: cached, repaired\n" (Symbol.to_string s.name);
    if !counting then st.reuses <- st.reuses + 1;
    match (thunk_of s).result with Some r -> r | None -> fail "a repaired thunk's result"
  end
  else begin
    (* (performance mode: the old trace left for the evaluation to reuse) *)
    if !e.history_on then Array.iter remove_edge trace;
    !e.meta <- !e.meta + 1;
    let m = !e.meta in
    (match s.node with
    | N_thunk t ->
        if !e.history_on then t.trace <- [||];
        t.result <- None
    | _ -> ());
    if !e.history_on then !e.versions <- SM.add s.name m !e.versions;
    log_node s m;
    (if !e.history_on then ev (History.Add_node { space = Some s.name; meta_time = m }));
    (if !e.history_on then ev (History.Repair_end (nid, Reevaluated)));
    if log_on then Printf.eprintf "force %s: re-evaluated\n" (Symbol.to_string s.name);
    if !counting then st.reevaluations <- st.reevaluations + 1;
    evaluate s demand
  end

(* Run a thunk's body, as Fumola's cache miss and force_end: its edges are its trace; at the end the meta-time ticks,
   the result is cached (the version logged again, with its result and trace), and the demand edge completed
   (ForceEnd; its action now the result, its meta-times the evaluation's, aligned, unless the thunk ends with a
   signaled edge in its trace -- then signaled: Nominal Adapton's all-clean-out; UpdateEdge). *)
and evaluate (s : slot) (demand : edge) : value =
  let t = thunk_of s in
  if s.active then fail "`%s` forces itself" (Symbol.to_string s.name);
  let old =
    if !e.history_on then begin
      Array.iter remove_edge t.trace;
      [||]
    end
    else begin
      Array.iter pend t.trace;
      t.trace
    end
  in
  let frame =
    { node = s; version = (if !e.history_on then version s.name else 0);
      meta_begin = !e.meta; fstart = !trace_len; saved_space = !e.space; old; opos = 0 }
  in
  s.active <- true;
  !e.stack <- frame :: !e.stack;
  !e.space <- t.space;
  let v =
    try run t.body
    with ex ->
      (match !e.stack with
      | f :: rest ->
          f.node.active <- false;
          !e.stack <- rest;
          !e.space <- f.saved_space;
          clear_trace f.fstart;
          unpend f.old
      | [] -> ());
      raise ex
  in
  !e.meta <- !e.meta + 1;
  let m = !e.meta in
  (match !e.stack with
  | f :: rest ->
      let trace = finish_trace f in
      if trace != f.old then unpend f.old;
      (match s.node with
      | N_thunk t ->
          t.result <- Some v;
          t.result_meta <- m;
          t.trace <- trace
      | _ -> ());
      f.node.active <- false;
      !e.stack <- rest;
      !e.space <- f.saved_space;
      log_node s f.version;
      (if !e.history_on then ev (History.Force_end demand.id));
      if demand.live then begin
        (match demand.action with
        | Forcing [] | Forced (_, []) -> demand.action <- Forced (v, [])
        | Forcing p | Forced (_, p) -> demand.action <- Forced ((match Proj.apply p v with Some y -> y | None -> v), p)
        | _ -> ());
        if demand.hist != no_hist then demand.hist.meta_times <- (f.meta_begin, m);
        demand.signaled <- false
      end;
      if any_signaled trace then set_signaled demand true;
      (if !e.history_on then ev (History.Update_edge demand.id));
      log_edge demand
  | [] -> fail "the stack");
  v

let force_slot ?(repairing = detached) ?(proj = Proj.none) s t = force_inner repairing proj s t

let force_named ?(proj = Proj.none) id =
  let s = slot_find id in
  match s.node with
  | N_thunk t -> force_inner detached proj s t
  | N_cell _ -> fail "force of `%s`, a cell; get it" (Symbol.to_string id)
  | N_none -> fail "force of `%s`, which no thunk is named" (Symbol.to_string id)

(** [force t]: a thunk's result (Fumola: [force t]), computed now, repaired, or reused, and the force recorded. *)
let force (t : 'a thunk) : 'a =
  let v = force_named t.thunk_name in
  if !counting then st.forces <- st.forces + 1;
  Obj.obj v

(** [force_at t p]: [p] of the thunk's result, as [E[force t]] for the projection [E] (Proj): the result is computed,
    repaired or reused as by [force], but the edge depends on that part alone, so a repair that finds the part
    unchanged stops here. Read it at the part's type. *)
let force_at (t : 'a thunk) (p : Proj.t) : 'b =
  let v = force_named ~proj:p t.thunk_name in
  if !counting then st.forces <- st.forces + 1;
  match Proj.apply p v with
  | Some x -> Obj.obj x
  | None -> fail "force of `%s`: no part %s" (Symbol.to_string t.thunk_name) (Proj.to_string ~show:History.show p)

(** [memo name f arg]: put a thunk and force it (Fumola: [force (name := thunk { body })]). *)
let memo name f arg = force (thunk name f arg)

(** [within_space s f]: run [f] with the current space extended by [s] (Fumola: [do within space s { .. }]): every
    name put inside is taken within it, [s(name)]. *)
let within_space (space : Symbol.t) (f : unit -> 'r) : 'r =
  let saved = !e.space in
  !e.space <- Some (match saved with None -> space | Some outer -> Symbol.call outer space);
  match f () with
  | r ->
      !e.space <- saved;
      r
  | exception ex ->
      !e.space <- saved;
      raise ex

(** The current space (Fumola: [A.here()]). *)
let here () = !e.space

(** Read a cell without recording an edge (Fumola: [A.peek]). No meta-time passes and nothing is logged. *)
let peek (c : 'a cell) : 'a option = match node_find c.cell_name with Some (N_cell v) -> Some (Obj.obj v) | _ -> None

(** A thunk's cached result, if any, without forcing it or recording an edge. *)
let peek_thunk (t : 'a thunk) : 'a option =
  match node_find t.thunk_name with Some (N_thunk { result = Some v; _ }) -> Some (Obj.obj v) | _ -> None

(** Record a settled observation after an outer force. Published values are
    immutable, as required by change propagation. Hold the value itself, never
    the mutable slot or the printed representation. *)
let checkpoint (root : 'a thunk) =
  let en = !e and name = root.thunk_name in
  if en.history_on then begin
    let invalid () = invalid_arg "checkpoint requires a completed outer force of this root" in
    if en.stack <> [] then invalid ();
    let demand = match en.h_events with
      | (_, (History.Force_end id | History.Update_edge id)) :: _ -> id
      | _ -> invalid () in
    (match Stdlib.List.find_opt (fun (_, id, _) -> id = demand) en.h_edges with
     | Some (_, _, edge) when edge.source.space = None && edge.target.space = Some name -> ()
     | _ -> invalid ());
    let event_count = Stdlib.List.length en.h_events in
    let previous, old = match SM.find_opt name en.baselines with
      | Some (n, _) when n >= event_count -> invalid ()
      | Some (n, prev) -> Some n, prev
      | None -> None, SM.empty in
    let current = ref SM.empty in
    ST.iter (fun (s : slot) ->
      let add kind value =
        current := SM.add s.name (node_id s.name, kind, value) !current in
      match s.node with
      | N_none -> ()
      | N_cell v -> add "cell" (Some v)
      | N_thunk t -> add "result" t.result) !g.slots;
    let row _ before after =
      let version = Option.map (fun (id,_,_) -> id) in
      let kind, relation = match before, after with
        | Some (_,k,_), None -> k, "absent"
        | _, Some (_,k,None) -> k, "unevaluated"
        | None, Some (_,k,Some _) -> k, "new"
        | Some (_,k,Some v), Some (_,j,Some w) when k=j ->
            j, (if same_value v w then "same" else "changed")
        | _, Some (_,k,_) -> k, "unknown"
        | None,None -> assert false in
      Some History.{ before = version before; after = version after; kind; relation } in
    let comparisons = SM.merge row old !current |> SM.bindings |> Stdlib.List.rev_map snd in
    let cp = History.{event_count; previous; root = node_id name; comparisons} in
    en.baselines <- SM.add name (event_count, !current) en.baselines;
    en.checkpoints <- cp :: en.checkpoints
  end

(** Write a cell without an allocation edge (Fumola: [A.poke]), as a counter is written: the meta-time ticks; a value
    equal to the one there changes nothing; else a new version (a PokeNode event in history mode), and the cell's
    readers signaled, as a put does. *)
let poke (c : 'a cell) (v : 'a) = put_node ~poke:true c.cell_name (N_cell (Obj.repr v))

(* a copy of the graph and of the frames on the stack, every pointer among them to the copies (time linear in the
   graph) *)
let copy_graph (gr : graph) (stack : frame list) =
  let slots = ST.create (ST.length gr.slots) in
  ST.iter (fun (s : slot) -> ST.add slots { s with readers = [||]; nreaders = 0; dead = 0 }) gr.slots;
  let edges = Hashtbl.create 1024 in
  let slot (s : slot) = if s == nowhere then nowhere else ST.find slots s.name in
  let edge (x : edge) =
    match Hashtbl.find_opt edges x.id with
    | Some y -> y
    | None ->
        let y =
          { x with source = slot x.source; target = slot x.target; hist = (if x.hist == no_hist || x.hist == pending_hist then x.hist else { x.hist with source_meta = x.hist.source_meta }) }
        in
        Hashtbl.replace edges x.id y;
        y
  in
  ST.iter
    (fun (s : slot) ->
      let s' = slot s in
      for i = 0 to s.nreaders - 1 do
        let x = s.readers.(i) in
        if x.live || x.hist == pending_hist then readers_add s' (edge x)
      done;
      match s.node with
      | N_thunk t -> s'.node <- N_thunk { t with trace = Array.map edge t.trace }
      | _ -> ())
    gr.slots;
  let stack = Stdlib.List.map (fun f -> { f with node = slot f.node; old = Array.map edge f.old }) stack in
  let buf = Array.map edge (Array.sub !trace_buf 0 !trace_len) in
  ({ slots; nodes = gr.nodes; edges = gr.edges }, stack, buf)

(** [scratch f]: run [f], then put the graph back as it was (Fumola: [A.scratch]). [f] runs on a copy of the graph
    (made in time linear in the graph), which is then dropped; the history's lists are persistent. *)
let scratch (f : unit -> 'r) : 'r =
  let saved = { !e with next_edge = !e.next_edge } in
  let saved_graph = !g in
  let saved_buf = !trace_buf and saved_len = !trace_len in
  let copy, stack, buf = copy_graph saved_graph saved.stack in
  g := copy;
  e := { saved with stack };
  trace_buf := buf;
  let restore () =
    e := saved;
    g := saved_graph;
    trace_buf := saved_buf;
    trace_len := saved_len
  in
  match f () with
  | r ->
      restore ();
      r
  | exception ex ->
      restore ();
      raise ex

(** The graph's size: (nodes, edges). *)
let graph_size () = (!g.nodes, !g.edges)
