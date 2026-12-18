(* A list-tree incremental isomorphism (Fumola: collections/listTree.fumola, adapton-rs: src/list_tree.rs).

   A list of named cells (List) becomes a chunked level tree, and the tree becomes a list again, each by a DCG: an
   edit to the list repairs the tree, and an edit to the tree repairs the list made from it. The tree also has edits
   of its own, which agree with the analogous edit on the list followed by building the tree again from scratch. So a
   program can keep its input as a tree and edit the tree directly, knowing it could always get back the list the tree
   stands for.

   The chunked level tree of a list, from scratch:
     - the chunks: the list cut before each element whose symbol has whole level K or above, except the first element.
       A chunk's head is its first element; its leaf is the cell [head-leaf] holding [Element (head, chunk)].
     - the tree over the chunks: the first chunk's leaf leftmost, and for each later chunk a node [head-binary] holding
       [Binary {symbol = head; level; left; right}], the right side beginning with that chunk. The highest level is at
       the root; of equal levels, the earlier node is above (Level_tree's rule, a Cartesian tree on the heads' levels).
   With K = 0 every element is a chunk of its own, and the tree is Level_tree.from_list's.

   The tree's edits (remove and replace an element, named by its symbol) put the cells a from-scratch build of the
   edited list would hold, with the same names, and leave the rest alone. They find their place by descending from the
   root, comparing positions in the list ([pos], given by the caller), so no edit walks the list. *)

open Engine

type 'x chunk = (Symbol.t * 'x) array
(** a chunk: (symbol, element) pairs, in list order *)

type 'x tree = 'x chunk Level_tree.tree
(** a chunked level tree in a cell *)

let boundary k s = Symbol.level s >= k * Symbol.level_unit
let leaf_name s = Symbol.tag s "leaf"
let binary_name s = Symbol.tag s "binary"

(* ---- list to tree *)

(* The chunk that begins with the list cell [c]: its elements, read one cell at a time up to the next boundary (that
   cell read too, to see where the chunk ends), and the cell after the chunk. *)
let read_chunk k (c : 'x List.list_cell) : 'x chunk * 'x List.t cell =
  let acc = ref [ (c.symbol, c.element) ] in
  let rec go (next : 'x List.t cell) =
    match get next with
    | Some (d : 'x List.list_cell) when not (boundary k d.symbol) ->
        acc := (d.symbol, d.element) :: !acc;
        go d.next
    | _ -> next
  in
  let rest = go c.next in
  (Array.of_list (Stdlib.List.rev !acc), rest)

(* Level_tree.from_list_rec, a chunk where it took an element: [left] the tree so far, the rest of the list in the
   cell [list]; the chunks whose heads are at [parent]'s level or below join [left], and the first above it stops. *)
let rec from_list_rec ((k, list, left, parent, nil) : int * 'x List.t cell * 'x tree * int option * 'x List.t cell) :
    'x tree * 'x List.t cell =
  match get list with
  | None -> (left, nil)
  | Some (c : 'x List.list_cell) ->
      let level = Symbol.level c.symbol in
      if Level_tree.level_lte level parent then begin
        let chunk, rest = read_chunk k c in
        let right_left = cell (leaf_name c.symbol) (Level_tree.Element (c.symbol, chunk)) in
        let right, next = memo (Symbol.tag c.symbol "rec1") from_list_rec (k, rest, right_left, Some level, nil) in
        let left2 = cell (binary_name c.symbol) (Level_tree.Binary { symbol = c.symbol; level; left; right }) in
        memo (Symbol.tag c.symbol "rec2") from_list_rec (k, next, left2, parent, nil)
      end
      else (left, list)

(** The chunked level tree of the list in the cell [head], chunked at whole level [k] (Fumola: [fromList]). *)
let from_list k (head : 'x List.t cell) : 'x tree option =
  match get head with
  | None -> None
  | Some c ->
      let nil : 'x List.t cell = cell (Symbol.text "(nilList)") None in
      let chunk, rest = read_chunk k c in
      let leaf = cell (leaf_name c.symbol) (Level_tree.Element (c.symbol, chunk)) in
      Some (fst (from_list_rec (k, rest, leaf, None, nil)))

(* ---- tree to stream to tree: the output *)

(* The output is the merge sort's with an append where it merges: Level_tree.reduce_up over the input tree, each leaf
   one cell of a chunk stream (Level_tree.chunk_cell), each node its left stream lazily appended to its right one, then
   Level_tree.chunk_stream_tree over the stream. So the treeFromList preparation step exercises the merge sort's whole
   shape, its merges aside. *)

(* the end of every stream: the thunk [(nilChunks)], which the program makes once, outside any space ([make_nil]) *)
let nil_name = Symbol.text "(nilChunks)"

(** Make the stream's end, [(nilChunks)] (Fumola: [`(nilChunks) := thunk { null }]), once, before the output. *)
let make_nil () : 'x Level_tree.chunk_list thunk = thunk nil_name Level_tree.nil_chunks ()

(* a leaf: its chunk as one stream cell, the elements as (element, symbol), as the merge sort's output chunks are *)
let stream_leaf (head : Symbol.t) (chunk : 'x chunk) : 'x Level_tree.chunk_list =
  Some { Level_tree.chunk = Array.map (fun (s, x) -> (x, s)) chunk; name = head; next = thunk_at nil_name }

(* [xs] then [ys], lazily: each cell of [xs] again, its rest a thunk named by its chunk's name (in the node's space) *)
let rec append ((xs : 'x Level_tree.chunk_list), (ys : 'x Level_tree.chunk_list)) : 'x Level_tree.chunk_list =
  match xs with
  | None -> ys
  | Some c -> Some { c with next = thunk c.name append_rest (c, ys) }

and append_rest (((c : 'x Level_tree.chunk_cell), ys) : 'x Level_tree.chunk_cell * 'x Level_tree.chunk_list) =
  append (force c.next, ys)

(* a node: within the space [append(symbol)], as lazyMergeSort's merges run within [merge-symbol] *)
let stream_binary (symbol : Symbol.t) xs ys = within_space (Symbol.call (Symbol.text "append") symbol) (fun () -> append (xs, ys))

(** The tree's elements as a chunk stream (Fumola: [ListTree.stream]): [reduceUp] with [stream_leaf] and an append. *)
let stream (t : 'x tree option) : 'x Level_tree.chunk_list =
  match t with None -> None | Some t -> Level_tree.reduce_up (get t) None stream_leaf stream_binary

(** The output: the level tree over the stream (Fumola: [ListTree.outTree]), as the merge sort makes its output. *)
let out_tree (t : 'x tree option) : 'x Level_tree.out_chunk Level_tree.tree option = Level_tree.chunk_stream_tree (stream t)

(* ---- the merge sort: the same shape, a merge where the append was *)

(* Level_tree.reduce_up with an environment [env] passed to the leaf and node functions, inside each node's memo
   argument (so the functions stay static and a node's thunk is reused when nothing it holds changed); the thunks are
   reduce_up's, named by the nodes' symbols *)
let rec reduce_env t env empty element binary =
  match t with
  | Level_tree.Empty -> empty
  | Level_tree.Element (s, x) -> element env s x
  | Level_tree.Binary { symbol; _ } -> memo symbol reduce_env_gap (t, env, empty, element, binary)

and reduce_env_gap (t, env, empty, element, binary) =
  match t with
  | Level_tree.Binary { left; right; symbol; _ } ->
      (* (the left side first, as Rust and Fumola evaluate) *)
      let l = reduce_env (get left) env empty element binary in
      let r = reduce_env (get right) env empty element binary in
      binary env symbol l r
  | _ -> assert false

(* a leaf: its chunk sorted (Level_tree.leaf_sorted_by, the thunk chunkSort(head)) *)
let sort_leaf ((_k, le) : int * ('x -> 'x -> bool)) (head : Symbol.t) (chunk : 'x chunk) : 'x Level_tree.chunk_list =
  Level_tree.leaf_sorted_by head chunk (thunk_at nil_name) le

(* a node: its sides' sorted streams merged lazily (Level_tree.chunk_merge_by), within cmerge(symbol) *)
let sort_binary ((k, le) : int * ('x -> 'x -> bool)) (symbol : Symbol.t) xs ys =
  within_space (Symbol.call (Symbol.text "cmerge") symbol) (fun () -> Level_tree.chunk_merge_by (xs, 0, ys, 0, k, thunk_at nil_name, le))

(** The tree's elements sorted, as a chunk stream (Fumola: [ListTree.sortedStream]): reduceUp, each leaf's chunk
    sorted, each node merging its sides lazily, the merged stream re-cut into chunks at whole level [k]. [le a b] when
    [a] may come before [b]; the sort is stable. *)
let sorted_stream k (le : 'x -> 'x -> bool) (t : 'x tree option) : 'x Level_tree.chunk_list =
  match t with None -> None | Some t -> reduce_env (get t) (k, le) None sort_leaf sort_binary

(** The merge sort's output: the level tree over the sorted stream (Fumola: [ListTree.sortTree]). *)
let sort_tree k le (t : 'x tree option) : 'x Level_tree.out_chunk Level_tree.tree option =
  Level_tree.chunk_stream_tree (sorted_stream k le t)

(** The elements of an output tree, in order, read with [peek] (Fumola: [ListTree.peekVals]): a correctness check,
    outside the semantics, recording no edge. *)
let peek_out_vals (t : 'x Level_tree.out_chunk Level_tree.tree option) : 'x array =
  let acc = ref [] in
  let rec walk (t : 'x Level_tree.out_chunk Level_tree.tree) =
    match peek t with
    | Some (Level_tree.Element (_, chunk)) -> acc := chunk :: !acc
    | Some (Level_tree.Binary { left; right; _ }) ->
        walk left;
        walk right
    | _ -> ()
  in
  Option.iter walk t;
  Array.concat (Stdlib.List.rev_map (Array.map fst) !acc)

(* ---- the tree's edits *)

(* a step down from a node: the node's cell, what it held, and the side taken *)
type 'x step = { at : 'x tree; node : 'x chunk Level_tree.level_tree; went_left : bool }

(* put [sub] where the last step of [path] (the nearest first) led, or in [root] when the path is empty *)
let replace_child (root : 'x tree option cell) (path : 'x step Stdlib.List.t) (sub : 'x tree option) =
  match path with
  | [] -> put root sub
  | { at; node = Level_tree.Binary b; went_left } :: _ -> (
      match sub with
      | Some sub -> put at (if went_left then Level_tree.Binary { b with left = sub } else Level_tree.Binary { b with right = sub })
      | None -> assert false)
  | _ -> assert false

(* the two sides joined, the first chunk of [r] dropped and [tail] (what remains of it) appended to the last chunk of
   [l]; of two nodes the higher level is above, the earlier (in [l]) of equal levels; the cell of the result *)
let rec join (l : 'x tree) (r : 'x tree) (tail : 'x chunk) : 'x tree =
  match (get l, get r) with
  | Level_tree.Element (h, a), Level_tree.Element _ ->
      put l (Level_tree.Element (h, Array.append a tail));
      l
  | Level_tree.Binary x, rn when match rn with Level_tree.Binary y -> x.level >= y.level | _ -> true ->
      let right = join x.right r tail in
      put l (Level_tree.Binary { x with right });
      l
  | _, Level_tree.Binary y ->
      let left = join l y.left tail in
      put r (Level_tree.Binary { y with left });
      r
  | _ -> assert false

(* the cells of the first chunk of [t] *)
let rec first_chunk (t : 'x tree) : 'x chunk =
  match get t with
  | Level_tree.Element (_, c) -> c
  | Level_tree.Binary b -> first_chunk b.left
  | Level_tree.Empty -> [||]

(** Remove the element named [s] from the tree in [root] (Fumola: [ListTree.remove]), as removing it from the list
    and building the tree again would leave it. [pos] gives each symbol's position in the list. *)
let remove ~(pos : Symbol.t -> int) ~(space : Symbol.t) (root : 'x tree option cell) (s : Symbol.t) =
  let ps = pos s in
  let rec go (t : 'x tree) path =
    let node = get t in
    match node with
    | Level_tree.Binary b when Symbol.equal b.symbol s ->
        (* s heads a chunk after the first: its node goes, and the rest of its chunk joins the chunk before *)
        let tail = first_chunk b.right in
        let tail = Array.sub tail 1 (Array.length tail - 1) in
        replace_child root path (Some (join b.left b.right tail))
    | Level_tree.Binary b ->
        let went_left = ps < pos b.symbol in
        go (if went_left then b.left else b.right) ({ at = t; node; went_left } :: path)
    | Level_tree.Element (h, chunk) ->
        if not (Symbol.equal h s) then
          put t (Level_tree.Element (h, Array.of_list (Stdlib.List.filter (fun (t, _) -> not (Symbol.equal t s)) (Array.to_list chunk))))
        else if Array.length chunk > 1 then begin
          (* s heads the first chunk: the chunk is named for its next element now *)
          let e = fst chunk.(1) in
          let leaf = within_space space (fun () -> cell (leaf_name e) (Level_tree.Element (e, Array.sub chunk 1 (Array.length chunk - 1)))) in
          replace_child root path (Some leaf)
        end
        else begin
          (* s was the first chunk, alone: the next chunk is first now, and its node goes *)
          match path with
          | [] -> put root None
          | { node = Level_tree.Binary b; _ } :: up -> replace_child root up (Some b.right)
          | _ -> assert false
        end
    | Level_tree.Empty -> ()
  in
  match get root with None -> () | Some t -> go t []

(** Replace the element named [s] in the tree in [root] with [x] (Fumola: [ListTree.replace]). *)
let replace ~(pos : Symbol.t -> int) (root : 'x tree option cell) (s : Symbol.t) (x : 'x) =
  let ps = pos s in
  let rec go (t : 'x tree) =
    match get t with
    | Level_tree.Binary b -> go (if ps < pos b.symbol then b.left else b.right)
    | Level_tree.Element (h, chunk) -> put t (Level_tree.Element (h, Array.map (fun (t, y) -> if Symbol.equal t s then (t, x) else (t, y)) chunk))
    | Level_tree.Empty -> ()
  in
  match get root with None -> () | Some t -> go t

(* ---- from scratch, for checks: no graph *)

(** The tree's shape and contents as text, read with [peek] (no edges): [(left [head] right)], a leaf [{s=x, ..}].
    For tests: comparing it with [scratch_text] checks the incremental tree against a build from scratch. *)
let rec peek_text ~(show : 'x -> string) (t : 'x tree) : string =
  match peek t with
  | Some (Level_tree.Element (_, c)) -> "{" ^ String.concat "," (Array.to_list (Array.map (fun (s, x) -> Symbol.to_string s ^ "=" ^ show x) c)) ^ "}"
  | Some (Level_tree.Binary b) -> "(" ^ peek_text ~show b.left ^ " " ^ Symbol.to_string b.symbol ^ " " ^ peek_text ~show b.right ^ ")"
  | Some Level_tree.Empty -> "{}"
  | None -> "?"

(** The same text for the chunked level tree of [items] at whole level [k], computed directly from the definition. *)
let scratch_text ~(show : 'x -> string) k (items : (Symbol.t * 'x) array) : string =
  let n = Array.length items in
  if n = 0 then "-"
  else begin
    (* the chunks *)
    let chunks = ref [] and cur = ref [ items.(0) ] in
    for i = 1 to n - 1 do
      if boundary k (fst items.(i)) then begin
        chunks := Array.of_list (Stdlib.List.rev !cur) :: !chunks;
        cur := [ items.(i) ]
      end
      else cur := items.(i) :: !cur
    done;
    let chunks = Array.of_list (Stdlib.List.rev (Array.of_list (Stdlib.List.rev !cur) :: !chunks)) in
    let leaf c = "{" ^ String.concat "," (Array.to_list (Array.map (fun (s, x) -> Symbol.to_string s ^ "=" ^ show x) c)) ^ "}" in
    (* the tree over chunks lo..hi: the highest head among lo+1..hi at the root, the earliest of equal levels *)
    let rec tree lo hi =
      if lo = hi then leaf chunks.(lo)
      else begin
        let best = ref (lo + 1) in
        for j = lo + 2 to hi do
          if Symbol.level (fst chunks.(j).(0)) > Symbol.level (fst chunks.(!best).(0)) then best := j
        done;
        "(" ^ tree lo (!best - 1) ^ " " ^ Symbol.to_string (fst chunks.(!best).(0)) ^ " " ^ tree !best hi ^ ")"
      end
    in
    tree 0 (Array.length chunks - 1)
  end
