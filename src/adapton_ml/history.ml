(* The graph's history, kept in history mode (ADAPTON_HISTORY=1): every event, every node version and every edge as it
   was made or changed, in order. It is Fumola's History (fumola/system/adapton.fumola's PeekInfo) with the same three
   parts, the same events and the same identities, as adapton-rs's (src/history.rs), so the three implementations of
   Adapton in the Adapton organization can compare logs of one program (Adapton/adapton-consensus). Values and thunk
   bodies are kept as text, printed by [show]: each language shows its own values its own way.

   - A meta-time counts the engine's steps, as Fumola's: one more at each put, poke, get, force, end of an evaluation
     and re-evaluation. Every item carries the meta-time it was made at.
   - A node id is (space, time, meta-time): the node's full name ([None]: the top level, Fumola's [Here]), the time
     (always [Now]: no symbolic time here) and the meta-time of the version.
   - An edge id counts from 1001, as Fumola's. *)

type node_id = { space : Symbol.t option; meta_time : int }
type outcome = Aligned | Reevaluated

type event =
  | Add_node of node_id  (** a put made a node (a version) *)
  | Poke_node of node_id  (** a poke made a node: no allocation edge follows *)
  | Add_edge of int
  | Update_edge of int  (** a completed force updated its edge *)
  | Remove_edge of int  (** an edge left the live graph: a re-evaluated thunk's old trace *)
  | Force_begin of int * int option  (** by this edge; the cached result's meta-time when it found one *)
  | Force_end of int
  | Signaling_begin of node_id
  | Signaling_end of node_id
  | Edge_signaled of int
  | Repair_begin of node_id
  | Repair_end of node_id * outcome
  | Edge_aligned of int
  | Time_begin of string
      (** a timed span begins here (Engine.time_begin): where the clock starts, placed in the history so that every
          implementation times the same span; it takes no meta-time *)
  | Time_end of string * int array
      (** the timed span ends here, with what the engine counted within it: puts, gets, forces, misses,
          re-evaluations and reuses, in that order (the standard's third part) *)

type node =
  | Non_thunk of string  (** a cell's value, as text *)
  | Thunk of { body : string; trace : int list; space : Symbol.t option; result : (int * string) option }

type action =
  | A_force_begin of string * string option  (** a force under way: the thunk, as text, and its projection, if any *)
  | A_force of string * string * string option  (** a completed force: the thunk, the result seen, the projection *)
  | A_put of string  (** an allocation: what was put *)
  | A_get of string * string option  (** a read: the value seen and the projection, if any (Proj) *)

type edge = { source : node_id; target : node_id; action : action; meta_times : int * int; signaled : bool }

type comparison = { before : node_id option; after : node_id option; kind : string; relation : string }
type checkpoint = { event_count : int; previous : int option; root : node_id; comparisons : comparison list }

type t = {
  checkpoints : checkpoint list;
  events : (int * event) list;  (** (meta-time, event), in order *)
  nodes : (int * node_id * node) list;  (** (meta-time, version, node as it stood), in order *)
  edges : (int * int * edge) list;  (** (meta-time, edge id, edge as it stood), in order *)
}

(* ---- values as text: OCaml's own way, structurally (no types at run time), at most [limit] characters *)

let limit = 240

let show (v : Obj.t) : string =
  let b = Buffer.create 64 in
  let rec go depth v =
    if Buffer.length b > limit then ()
    else if Obj.is_int v then Buffer.add_string b (string_of_int (Obj.obj v : int))
    else
      let tag = Obj.tag v in
      if tag = Obj.string_tag then Buffer.add_string b (Printf.sprintf "%S" (Obj.obj v : string))
      else if tag = Obj.double_tag then Buffer.add_string b (string_of_float (Obj.obj v : float))
      else if tag = Obj.closure_tag || tag = Obj.infix_tag then Buffer.add_string b "<fun>"
      else if tag = Obj.custom_tag || tag = Obj.abstract_tag || tag = Obj.double_array_tag then Buffer.add_string b "<abstr>"
      else if tag = Obj.lazy_tag || tag = Obj.forward_tag || tag = Obj.object_tag then Buffer.add_string b "<lazy>"
      else if depth > 8 then Buffer.add_string b "..."
      else begin
        if tag <> 0 then Buffer.add_string b (Printf.sprintf "#%d" tag);
        Buffer.add_char b '(';
        for i = 0 to Obj.size v - 1 do
          if i > 0 then Buffer.add_string b ", ";
          go (depth + 1) (Obj.field v i)
        done;
        Buffer.add_char b ')'
      end
  in
  go 0 v;
  if Buffer.length b > limit then Buffer.sub b 0 limit ^ "..." else Buffer.contents b

(* ---- JSON, as Fumola's IntoJSON writes it *)

let js s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | '\r' -> Buffer.add_string b "\\r"
      | '\t' -> Buffer.add_string b "\\t"
      | c when Char.code c < 0x20 || Char.code c >= 0x7f -> Buffer.add_string b (Printf.sprintf "\\u%04x" (Char.code c))
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

let array f l = "[\n" ^ String.concat ",\n" (Stdlib.List.map f l) ^ "\n]"
let space = function None -> "Here" | Some s -> Symbol.to_string s
let node_id_json n = Printf.sprintf "[%s,%s,%s]" (js (space n.space)) (js "Now") (js (string_of_int n.meta_time))
let edge_id_json e = js (string_of_int e)

let event_json (m, ev) =
  let body =
    match ev with
    | Add_node n -> ", \"type\": \"addNode\", \"nodeId\": " ^ node_id_json n
    | Poke_node n -> ", \"type\": \"pokeNode\", \"nodeId\": " ^ node_id_json n
    | Add_edge x -> ", \"type\": \"addEdge\", \"edgeId\": " ^ edge_id_json x
    | Update_edge x -> ", \"type\": \"updateEdge\", \"edgeId\": " ^ edge_id_json x
    | Remove_edge x -> ", \"type\": \"removeEdge\", \"edgeId\": " ^ edge_id_json x
    | Force_begin (x, hit) ->
        ", \"type\": \"forceBegin\", \"edgeId\": " ^ edge_id_json x
        ^ (match hit with None -> ", \"cacheMiss\": true" | Some m -> ", \"cacheHit\": " ^ string_of_int m)
    | Force_end x -> ", \"type\": \"forceEnd\", \"edgeId\": " ^ edge_id_json x
    | Signaling_begin n -> ", \"type\": \"signalingBegin\", \"nodeId\": " ^ node_id_json n
    | Signaling_end n -> ", \"type\": \"signalingEnd\", \"nodeId\": " ^ node_id_json n
    | Edge_signaled x -> ", \"type\": \"edgeSignaled\", \"edgeId\": " ^ edge_id_json x
    | Repair_begin n -> ", \"type\": \"repairBegin\", \"nodeId\": " ^ node_id_json n
    | Repair_end (n, o) ->
        ", \"type\": \"repairEnd\", \"nodeId\": " ^ node_id_json n ^ ", \"outcome\": "
        ^ (match o with Aligned -> "\"aligned\"" | Reevaluated -> "\"reevaluated\"")
    | Edge_aligned x -> ", \"type\": \"edgeAligned\", \"edgeId\": " ^ edge_id_json x
    | Time_begin l -> ", \"type\": \"timeBegin\", \"span\": " ^ js l
    | Time_end (l, c) ->
        ", \"type\": \"timeEnd\", \"span\": " ^ js l ^ ", \"counts\": ["
        ^ String.concat "," (Array.to_list (Array.map string_of_int c)) ^ "]"
  in
  Printf.sprintf "{ \"metaTime\":%d%s}" m body

let node_json = function
  | Non_thunk v -> Printf.sprintf "{ \"type\": \"nonThunk\" , \"value\": %s}" (js v)
  | Thunk { body; trace; space = s; result } ->
      Printf.sprintf "{ \"type\": \"thunk\" , \"body\": %s, \"trace\": %s, \"space\": %s, \"result\": %s}" (js body)
        (array edge_id_json trace) (js (space s))
        (match result with None -> "null" | Some (m, v) -> Printf.sprintf "[%s, %s]" (js (string_of_int m)) (js v))

(* a projected edge's projection (none: nothing written, so a history without projections is as before) *)
let proj_json = function None -> "" | Some p -> Printf.sprintf ", \"projection\": %s" (js p)

let action_json = function
  | A_force (t, v, p) ->
      Printf.sprintf "{ \"type\": \"force\" , \"thunk\": %s, \"value\": %s%s}" (js t) (js v) (proj_json p)
  | A_force_begin (t, p) -> Printf.sprintf "{ \"type\": \"forceBegin\" , \"thunk\": %s%s}" (js t) (proj_json p)
  | A_put v -> Printf.sprintf "{ \"type\": \"put\" , \"value\": %s}" (js v)
  | A_get (v, p) -> Printf.sprintf "{ \"type\": \"get\" , \"value\": %s%s}" (js v) (proj_json p)

(* (with the status, which Fumola's fromEdge leaves out, last) *)
let edge_json e =
  let a, z = e.meta_times in
  Printf.sprintf "{ \"source\":%s, \"target\": %s, \"action\": %s, \"metaTimes\": %s, \"status\": %s}" (node_id_json e.source)
    (node_id_json e.target) (action_json e.action)
    (if a = z then string_of_int a else Printf.sprintf "[%d, %d]" a z)
    (if e.signaled then "\"signaled\"" else "\"aligned\"")

let checkpoint_json c =
  let optional f = function None -> "null" | Some x -> f x in
  let row r =
    Printf.sprintf {|{"before":%s,"after":%s,"kind":%s,"relation":%s}|}
      (optional node_id_json r.before) (optional node_id_json r.after) (js r.kind) (js r.relation) in
  Printf.sprintf {|{"eventCount":%d,"previousEventCount":%s,"root":%s,"comparisons":%s}|}
    c.event_count (optional string_of_int c.previous) (node_id_json c.root) (array row c.comparisons)

(** The whole history in Fumola's JSON: [{ "events": [...], "nodes": [...], "edges": [...] }], as IntoJSON's
    fromEvents, fromNodeHistoryItems and fromEdgeHistoryItems write each part. *)
let to_json (h : t) =
  Printf.sprintf "{ \"events\": \n%s\n,\n\"nodes\": \n%s\n,\n\"edges\": \n%s%s\n\n}" (array event_json h.events)
    (array
       (fun (m, id, n) -> Printf.sprintf "{ \"metaTime\":%d, \"nodeId\": %s, \"node\": %s}" m (node_id_json id) (node_json n))
       h.nodes)
    (array
       (fun (m, id, e) -> Printf.sprintf "{ \"metaTime\":%d, \"edgeId\": %s, \"edge\": %s}" m (edge_id_json id) (edge_json e))
       h.edges)
    (match h.checkpoints with [] -> "" | cs -> {|,"checkpoints":|} ^ array checkpoint_json cs)
