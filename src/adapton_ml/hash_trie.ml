(* Hash tries: finite maps from symbols, as Adapton structures whose lookups are themselves incremental.

   The structure is William Pugh and Tim Teitelbaum's hash trie ("Incremental computation via function caching",
   POPL 1989, pp. 315-328, doi:10.1145/75277.75305, section 6): each bit of a key's hash says left or right, so a
   trie's shape is a function of its keys alone, not of the order they were added in. The Motoko base library's Trie
   adapts it (dfinity/motoko-base, src/Trie.mo; first stdlib/trie.as in dfinity/motoko, 8953b59d4a, 2019-03-07). This
   one differs from both in three ways, each so that a small edit to a program makes a small change to its maps:

   - The nodes are thunks named by the map's name and the path to them (Symbol.call map "/0110"), and a branch holds
     its children's handles (names), not their contents. A branch's contents depend only on which keys' paths pass
     through it and which version of the map made it, so a change to a value changes one leaf, and nothing above it.
   - Each lookup, not only each binding, creates the path it follows: the nodes are thunks, forced on demand, so the
     empty map is a full tree of the chosen depth, made only where lookups go. A lookup's result then depends on the
     nodes on its own path alone, all the way to its leaf: binding a key elsewhere in the same subtree changes nodes
     the lookup never read. Its edges are projected (Proj): from each branch, the one child it takes; from the leaf,
     the value under its key. So a change beside it, even in its own leaf, signals it nothing.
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

type 'v node =
  | Branch of 'v node thunk * 'v node thunk  (** the subtrees for bit 0 and bit 1, by handle *)
  | Leaf of (Symbol.t * 'v) Stdlib.List.t  (** at the full depth: the keys here and their values, sorted by key *)

type 'v t = { name : Symbol.t; depth : int; root : 'v node thunk }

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

(* ---- the empty map: a full tree of the chosen depth, every node made only when forced *)

let rec empty_node ((name, depth, path) : Symbol.t * int * string) : 'v node =
  if String.length path - 1 = depth then Leaf []
  else
    let child c = thunk (node_name name (path ^ c)) empty_node (name, depth, path ^ c) in
    Branch (child "0", child "1")

(** The empty map named [name], of depth [depth] (see [depth_for]). *)
let empty ~name ~depth : 'v t =
  if depth < 0 || depth > 61 then invalid_arg "Hash_trie.empty: depth";
  { name; depth; root = thunk (node_name name "/") empty_node (name, depth, "/") }

(* ---- a new version: the nodes on one key's path made anew, the rest shared *)

type 'v op = Set of 'v | Remove

let rec update k op = function
  | [] -> ( match op with Set v -> [ (k, v) ] | Remove -> [])
  | ((k', _) as kv) :: rest ->
      let c = Symbol.compare k k' in
      if c < 0 then match op with Set v -> (k, v) :: kv :: rest | Remove -> kv :: rest
      else if c = 0 then match op with Set v -> (k, v) :: rest | Remove -> rest
      else kv :: update k op rest

(* the node of version [name] at [path] on [k]'s path, from [old], the previous version's node there *)
let rec version_node ((name, path, k, op, old) : Symbol.t * string * Symbol.t * 'v op * 'v node thunk) : 'v node =
  match force old with
  | Leaf kvs -> Leaf (update k op kvs)
  | Branch (l, r) ->
      let b = bit k (String.length path - 1) in
      let path' = path ^ if b = 0 then "0" else "1" in
      let child = thunk (node_name name path') version_node (name, path', k, op, if b = 0 then l else r) in
      if b = 0 then Branch (child, r) else Branch (l, child)

let change m ~name k op = { m with name; root = thunk (node_name name "/") version_node (name, "/", k, op, m.root) }

(** [add m ~name k v]: [m] with [k] bound to [v], a new version named [name]. *)
let add m ~name k (v : 'v) : 'v t = change m ~name k (Set v)

(** [remove m ~name k]: [m] without [k], a new version named [name]; [k]'s path stays, its leaf without [k]. *)
let remove m ~name k : 'v t = change m ~name k Remove

(* ---- lookups *)

(** [find m k]: the value bound to [k], if any. It forces the nodes on [k]'s path, from the root to its leaf, each
    by a projected edge: from a branch the child taken, from the leaf the value under [k]. *)
let find (m : 'v t) (k : Symbol.t) : 'v option =
  let rec go node i =
    if i = m.depth then (force_at node [ Proj.Field 0; Proj.key k ] : 'v option)
    else go (force_at node [ Proj.Field (bit k i) ] : 'v node thunk) (i + 1)
  in
  go m.root 0

(** Every binding, in path order (bit 0 first) and within a leaf by key: it forces the whole tree, [2^depth] leaves. *)
let bindings (m : 'v t) : (Symbol.t * 'v) Stdlib.List.t =
  let rec go node acc =
    match force node with Leaf kvs -> kvs :: acc | Branch (l, r) -> go l (go r acc)
  in
  Stdlib.List.concat (go m.root [])

(* ---- filtering, keeping every path *)

let rec filter_node ((name, path, keep, old) : Symbol.t * string * (Symbol.t -> 'v -> bool) * 'v node thunk) : 'v node =
  match force old with
  | Leaf kvs -> Leaf (Stdlib.List.filter (fun (k, v) -> keep k v) kvs)
  | Branch (l, r) ->
      let child c t = thunk (node_name name (path ^ c)) filter_node (name, path ^ c, keep, t) in
      Branch (child "0" l, child "1" r)

(** [filter m ~name keep]: the bindings of [m] that [keep] keeps, a new version named [name], every path as in [m]
    (none shortened), each node made when forced. [keep] should be a top-level function, so that the version's thunks
    are the same across a re-run (a closure made afresh is a new thunk each time). *)
let filter (m : 'v t) ~name (keep : Symbol.t -> 'v -> bool) : 'v t =
  { m with name; root = thunk (node_name name "/") filter_node (name, "/", keep, m.root) }
