(* Hash tries: finite maps from symbols, as Adapton structures whose lookups are themselves incremental.

   The structure is William Pugh and Tim Teitelbaum's hash trie ("Incremental computation via function caching",
   POPL 1989, pp. 315-328, doi:10.1145/75277.75305, section 6): each bit of a key's hash says left or right, so a
   trie's shape is a function of its keys alone, not of the order they were added in. The Motoko base library's Trie
   adapts it (dfinity/motoko-base, src/Trie.mo; first stdlib/trie.as in dfinity/motoko, 8953b59d4a, 2019-03-07). This
   one differs from both in three ways, each so that a small edit to a program makes a small change to its maps:

   - The nodes are cells named by the map's name and the path to them (Symbol.call map "/0110"), and a branch holds
     its children's handles (names), not their contents. A branch's contents depend only on which keys' paths pass
     through it and which version of the map made it, so a change to a value changes one leaf, and nothing above it.
     They are cells, not thunks, so that signaling stops early: a put compares a node's new contents with its old at
     once, so re-adding a binding with a new value signals nothing from the unchanged branches on its path, only from
     its leaf. (A thunk replaced by another always signals the edges that forced it, its new result not yet known.)
   - Every path exists before any lookup follows it: the empty map is a full tree of the chosen depth, 2^depth leaves,
     made at once (about half as many leaves as keys, by [depth_for], so its size is linear in the map's). A lookup's
     result then depends on the nodes on its own path alone, all the way to its leaf, never on an empty subtree higher
     up: binding a key elsewhere in the same subtree changes nodes the lookup never read. (No cell is read without
     recording the read: an unrecorded read, as [peek] makes, would leave a dependency the graph cannot repair.)
     Its reads are projected (Proj): from each branch, the one child it takes; from the leaf, the value under its key.
     So a change beside it, even in its own leaf, signals it nothing.
   - The depth is fixed for the map, chosen from the number of keys expected ([depth_for]), not grown as leaves fill,
     as Trie.mo's is (it splits a leaf past eight keys), since growing moves keys and renames paths across small
     edits. And no operation shortens a path: Trie.mo's filter rebuilds branches with combineReducedNodes, which lifts
     a leaf beside an empty sibling into its parent's place, so a key's position stops being a function of its hash.
     Here removing and filtering leave the path in place, its leaf with fewer keys.

   A map is persistent: [add m ~name k v] is a new version, named [name], sharing every node of [m] off [k]'s path.
   Versions are named by the caller, say by the binding site's symbol, so that across a re-run the same version gets
   the same name. A key's path is the low [depth] bits of its symbol's hash (SipHash-1-3 of its printed form, which
   Fumola, adapton-rs and adapton-lean compute too), bit 0 first. A leaf holds its keys sorted by [Symbol.compare]. *)

open Engine

(* Every node carries its subtree's number of keys, first, so that [Proj.Field 0] is the size of a branch and of a leaf
   alike: [size] reads it from the root in one projected get, and a lookup's projected gets (a child's handle, a leaf's
   value under a key) do not see it change. Writers read whole branches. A rename can therefore trigger
   repair solely through changed counts. [add_root] suppresses intermediate counts on rewritten paths. *)
type 'v node =
  | Branch of int * 'v node cell * 'v node cell  (** the keys below; the subtrees for bit 0 and bit 1, by handle *)
  | Leaf of int * (Symbol.t * 'v) Stdlib.List.t
      (** at the full depth: the number of keys here; the keys and their values, sorted by key *)

(** A version of a map: its name, its depth and its root's cell. *)
type 'v t = { name : Symbol.t; depth : int; root : 'v node cell }

(** The name of the node at a path ("/" for the root, "/01" for left then right) in the map version [name]. *)
let node_name =
  (* Share only the immutable argument of the call, never the version's name or a cell.
     Through depth 9 there are 1023 binary paths including the root. Bound the table
     even if callers supply arbitrary strings. Longer paths bypass it. *)
  let paths = Hashtbl.create 32 in
  let path_symbol path =
    if String.length path > 10 then Symbol.text path
    else
      match Hashtbl.find_opt paths path with
      | Some symbol -> symbol
      | None ->
          let symbol = Symbol.text path in
          if Hashtbl.length paths < 1023 then Hashtbl.add paths path symbol;
          symbol
  in
  fun name path -> Symbol.call name (path_symbol path)

(** Bit [i] of a key's path. *)
let bit (k : Symbol.t) i = (k.h lsr i) land 1

(** A key's path to depth [d], as text: ["/"] then a ['0'] or ['1'] per level, bit 0 first. *)
let path_of k d = "/" ^ String.init d (fun i -> if bit k i = 0 then '0' else '1')

(** The depth for a map of about [n] keys: each leaf holds between half a key and eight on average. Given the depth in
    use, it is kept while the load stays in that band (hysteresis: a few keys more or fewer never change it);
    otherwise the depth is chosen afresh, for at most two keys a leaf. *)
let depth_for ?current n =
  let fits d = let leaves = 1 lsl d in n <= 8 * leaves && (d = 0 || 2 * n >= leaves) in
  match current with
  | Some d when d >= 0 && d < 62 && fits d -> d
  | _ ->
      let d = ref 0 in
      while 2 * (1 lsl !d) < n && !d < 61 do incr d done;
      !d

(* the empty map's cells at [path] and below, every one, the leaves first *)
let rec empty_node name depth path : 'v node cell =
  let contents =
    if String.length path - 1 = depth then Leaf (0, [])
    else Branch (0, empty_node name depth (path ^ "0"), empty_node name depth (path ^ "1"))
  in
  cell (node_name name path) contents

(** The empty map named [name], of depth [depth] (see [depth_for]): all its [2^(depth+1) - 1] cells. *)
let empty ~name ~depth : 'v t =
  if depth < 0 || depth > 30 then invalid_arg "Hash_trie.empty: depth";
  { name; depth; root = empty_node name depth "/" }

(* ---- a new version: the cells on one key's path made anew, the rest shared *)

type 'v op = Set of 'v | Remove

let rec update k op = function
  | [] -> ( match op with Set v -> [ (k, v) ] | Remove -> [])
  | ((k', _) as kv) :: rest ->
      let c = Symbol.compare k k' in
      if c < 0 then match op with Set v -> (k, v) :: kv :: rest | Remove -> kv :: rest
      else if c = 0 then match op with Set v -> (k, v) :: rest | Remove -> rest
      else kv :: update k op rest

(* the version [name]'s cell at [path] on [k]'s path, from [old], the previous version's cell there, and the change in
   the number of keys below it (1, 0 or -1); a put of contents equal to what the cell holds already changes nothing and
   signals nothing *)
let rec version_node_with_counts full name path k op (old : 'v node cell) : 'v node cell * int =
  let contents, delta =
    match get old with
    | Leaf (n, kvs) ->
        let kvs' = update k op kvs in
        let d = Stdlib.List.length kvs' - n in
        (Leaf (n + d, kvs'), d)
    | Branch (n, l, r) ->
        let b = bit k (String.length path - 1) in
        let path' = path ^ if b = 0 then "0" else "1" in
        let child, d = version_node_with_counts full name path' k op (if b = 0 then l else r) in
        let count = if full || path = "/" then n + d else 0 in
        ((if b = 0 then Branch (count, child, r) else Branch (count, l, child)), d)
  in
  (cell (node_name name path) contents, delta)

let version_node name = version_node_with_counts true name

(** Use throughout a binary update chain to retain counts only at the root
    and leaves of newly written paths. Do not inspect internal counts. *)
let add_root m ~name k v =
  { m with name; root = fst (version_node_with_counts false name "/" k (Set v) m.root) }

let change m ~name k op = { m with name; root = fst (version_node name "/" k op m.root) }

(** [add m ~name k v]: [m] with [k] bound to [v], a new version named [name]: the cells on [k]'s path, [depth + 1] of
    them, the rest shared with [m]. Made again with the same name and an equal value, it changes nothing; with a new
    value, only its leaf changes. *)
let add m ~name k (v : 'v) : 'v t = change m ~name k (Set v)

(** [remove m ~name k]: [m] without [k], a new version named [name]; [k]'s path stays, its leaf without [k]. *)
let remove m ~name k : 'v t = change m ~name k Remove

(* ---- lookups *)

(** [find m k]: the value bound to [k], if any. It reads the cells on [k]'s path, from the root to its leaf, each by a
    projected get: from a branch the child taken, from the leaf the value under [k]. *)
let find =
  (* Every branch uses the same two projections. The leaf projection depends on k. *)
  let left = [ Proj.Field 1 ] and right = [ Proj.Field 2 ] in
  fun (m : 'v t) (k : Symbol.t) ->
  let rec go node i =
    if i = m.depth then (get_at node [ Proj.Field 1; Proj.key k ] : 'v option)
    else go (get_at node (if bit k i = 0 then left else right) : 'v node cell) (i + 1)
  in
  go m.root 0

(** [size m]: the number of keys bound in [m], read from its root's stored count by one projected get, so a reader of
    the size is signaled only when the count changes, not when a value does. *)
let size (m : 'v t) : int = get_at m.root [ Proj.Field 0 ]

(** Every binding, in path order (bit 0 first) and within a leaf by key: it reads every cell, [2^depth] leaves. *)
let bindings (m : 'v t) : (Symbol.t * 'v) Stdlib.List.t =
  let rec go node acc = match get node with Leaf (_, kvs) -> kvs :: acc | Branch (_, l, r) -> go l (go r acc) in
  Stdlib.List.concat (go m.root [])

(* ---- filtering, keeping every path *)

(** [filter m ~name keep]: the bindings of [m] that [keep] keeps, a new version named [name], every path as in [m]
    (none shortened): a cell for each of [m]'s. *)
let filter (m : 'v t) ~name (keep : Symbol.t -> 'v -> bool) : 'v t =
  let rec go (old : 'v node cell) path =
    let contents, n =
      match get old with
      | Leaf (_, kvs) ->
          let kvs' = Stdlib.List.filter (fun (k, v) -> keep k v) kvs in
          let n = Stdlib.List.length kvs' in
          (Leaf (n, kvs'), n)
      | Branch (_, l, r) ->
          let l', nl = go l (path ^ "0") in
          let r', nr = go r (path ^ "1") in
          (Branch (nl + nr, l', r'), nl + nr)
    in
    (cell (node_name name path) contents, n)
  in
  { m with name; root = fst (go m.root "/") }

(** Configurable branches with counts at the root and leaves. Choose a layout
    once per map family. Reusing a namespace with a different layout requires
    resetting the graph. The unqualified binary API above remains unchanged. *)
module Wide = struct
  type layout = Fixed of int | Program of int | Local of Symbol.t array
  type 'v node =
    | Branch of int * int * 'v node cell array
    | Leaf of int * (Symbol.t * 'v) list
  type 'v t = { name : Symbol.t; depth : int; root : 'v node cell }

  let width population =
    let rec grow w =
      if w = 6 || population <= 1 lsl (3 * w) then w else grow (w + 1)
    in
    grow 1

  let digit key d w = (Symbol.hash key lsr d) land ((1 lsl w) - 1)

  (* Array order follows the numeric digit. Paths always spell low bits first. *)
  let suffix i w =
    String.init w (fun j -> if i land (1 lsl j) = 0 then '0' else '1')

  let plan depth = function
    | Fixed w ->
        if w < 1 || w > 8 then invalid_arg "Wide.Fixed: expected 1..8 bits";
        fun _ _ -> w
    | Program n ->
        if n < 0 then invalid_arg "Wide.Program: negative population";
        let w = width n in
        fun _ _ -> w
    | Local keys ->
        let hist = Array.init (depth + 1) (fun d -> Array.make (1 lsl d) 0) in
        let seen = Hashtbl.create (Array.length keys) in
        Array.iter (fun key ->
          if not (Hashtbl.mem seen key) then (
            Hashtbl.add seen key ();
            let i = digit key 0 depth in
            hist.(depth).(i) <- hist.(depth).(i) + 1)) keys;
        for d = depth - 1 downto 0 do
          Array.iteri (fun i _ ->
            hist.(d).(i) <- hist.(d+1).(i) + hist.(d+1).(i + (1 lsl d))) hist.(d)
        done;
        fun d i -> width hist.(d).(i)

  let empty ~name ~depth ~layout =
    if depth < 0 || depth > 30 then invalid_arg "Wide.empty: depth";
    let choose = plan depth layout in
    let rec build path d code =
      let value =
        if d = depth then Leaf (0, [])
        else
          let w = min (depth - d) (choose d code) in
          Branch (0, w, Array.init (1 lsl w) (fun i ->
            build (path ^ suffix i w) (d+w) (code lor (i lsl d))))
      in
      cell (node_name name path) value
    in
    { name; depth; root = build "/" 0 0 }

  let size m : int = get_at m.root [Proj.Field 0]

  let find (m : 'v t) key : 'v option =
    let rec lookup node d =
      if d = m.depth then (get_at node [Proj.Field 1; Proj.key key] : 'v option)
      else
        let w : int = get_at node [Proj.Field 1] in
        let i = digit key d w in
        lookup (get_at node [Proj.Field 2; Proj.Index i] : 'v node cell) (d+w)
    in
    lookup m.root 0

  let change m ~name key op =
    let rec go path d node =
      let value, delta = match get node with
        | Leaf (n, pairs) ->
            let pairs = update key op pairs in
            let count = Stdlib.List.length pairs in
            Leaf (count, pairs), count - n
        | Branch (n, w, children) ->
            let i = digit key d w in
            let child, delta = go (path ^ suffix i w) (d+w) children.(i) in
            let copy = Array.copy children in
            copy.(i) <- child;
            Branch ((if d = 0 then n + delta else 0), w, copy), delta
      in
      cell (node_name name path) value, delta
    in
    { m with name; root = fst (go "/" 0 m.root) }

  let add m ~name key v = change m ~name key (Set v)
  let remove m ~name key = change m ~name key Remove

  (* Traverse in the same low-bit-first lexical order as binary bindings. *)
  let reverse_bits w i =
    let rec loop n acc =
      if n = w then acc else loop (n+1) ((acc lsl 1) lor ((i lsr n) land 1))
    in loop 0 0

  let bindings m =
    let rec go node acc = match get node with
      | Leaf (_, pairs) -> pairs :: acc
      | Branch (_, w, children) ->
          let out = ref acc in
          for j = Array.length children - 1 downto 0 do
            out := go children.(reverse_bits w j) !out
          done;
          !out
    in Stdlib.List.concat (go m.root [])

  let filter m ~name keep =
    let rec go path node =
      let value, total = match get node with
        | Leaf (_, pairs) ->
            let kept = Stdlib.List.filter (fun (k,v) -> keep k v) pairs in
            let n = Stdlib.List.length kept in
            Leaf (n, kept), n
        | Branch (_, w, children) ->
            let total = ref 0 in
            let copy = Array.copy children in
            for j = 0 to Array.length children - 1 do
              let i = reverse_bits w j in
              let child,n = go (path ^ suffix i w) children.(i) in
              copy.(i) <- child;
              total := !total + n
            done;
            Branch ((if path = "/" then !total else 0), w, copy), !total
      in
      cell (node_name name path) value, total
    in
    { m with name; root = fst (go "/" m.root) }
end
