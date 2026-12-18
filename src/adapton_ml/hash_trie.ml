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
   value under a key) do not see it change. The sizes are aux data, as a level tree's are: a new version's nodes on its
   key's path are made anew anyway, so keeping them costs nothing extra. *)
type 'v node =
  | Branch of int * 'v node cell * 'v node cell  (** the keys below; the subtrees for bit 0 and bit 1, by handle *)
  | Leaf of int * (Symbol.t * 'v) Stdlib.List.t
      (** at the full depth: the number of keys here; the keys and their values, sorted by key *)

(** A version of a map: its name, its depth and its root's cell. *)
type 'v t = { name : Symbol.t; depth : int; root : 'v node cell }

(** The name of the node at a path ("/" for the root, "/01" for left then right) in the map version [name]. *)
let node_name name path = Symbol.call name (Symbol.text path)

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
let rec version_node name path k op (old : 'v node cell) : 'v node cell * int =
  let contents, delta =
    match get old with
    | Leaf (n, kvs) ->
        let kvs' = update k op kvs in
        let d = Stdlib.List.length kvs' - n in
        (Leaf (n + d, kvs'), d)
    | Branch (n, l, r) ->
        let b = bit k (String.length path - 1) in
        let path' = path ^ if b = 0 then "0" else "1" in
        let child, d = version_node name path' k op (if b = 0 then l else r) in
        ((if b = 0 then Branch (n + d, child, r) else Branch (n + d, l, child)), d)
  in
  (cell (node_name name path) contents, delta)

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
let find (m : 'v t) (k : Symbol.t) : 'v option =
  let rec go node i =
    if i = m.depth then (get_at node [ Proj.Field 1; Proj.key k ] : 'v option)
    else go (get_at node [ Proj.Field (1 + bit k i) ] : 'v node cell) (i + 1)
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
