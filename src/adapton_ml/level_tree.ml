(* Level trees (Fumola's collections/levelTree.fumola, adapton-rs's src/level_tree.rs), and the chunked, demand-driven
   merge sort of Hazel report 92.

   A level tree is a sequence as a balanced binary tree whose shape is a function of its contents (Pugh and Teitelbaum,
   "Incremental computation via function caching", POPL 1989): each element's symbol has a level, and the tree is the
   one those levels determine, the highest at the root. Because the shape depends on the contents only, the same
   subsequence has the same subtree however it was reached, which is what lets a computation over it be reused after
   an edit elsewhere.

   Every function here is adapton-rs's, with the same names for its thunks, the same shapes and the same costs:
   [memo name f arg] is Fumola's [force (name := thunk { .. })], the closure's captured variables the argument. *)

open Engine

(** A level tree (Fumola: [LevelTree<X>]). *)
type 'x level_tree =
  | Empty
  | Element of Symbol.t * 'x  (** one element and its symbol *)
  | Binary of { symbol : Symbol.t; level : int; left : 'x tree; right : 'x tree }
      (** the elements of [left], then those of [right], split just before the element named [symbol] *)

and 'x tree = 'x level_tree cell
(** a level tree in a cell (Fumola: [LevelTree_<X>]) *)

let level_lte level = function None -> true | Some p -> level <= p

(* ---- sticky levels (Fumola's setStickyLevel, isSticky, stickySymbol, stickyInput) *)

(* the sticky level's cell (Fumola: `levelTree(`stickyLevel)), read by name alone, as Fumola's A.peek reads it *)
let sticky_name = Symbol.call (Symbol.text "levelTree") (Symbol.text "stickyLevel")

(** Symbols at whole level [l] and above become placeholders: an element with such a symbol gets a new symbol below
    the level, and its old symbol stays as an empty leaf, so that removing the element never moves the top of a
    division (report 85's sticky ancestors). Report 92 runs at K + 8. As Fumola's, the level lives in the cell
    [levelTree(stickyLevel)] (put here, in the current space), and [is_sticky] reads it with a peek, so choosing it
    records no dependency; [Engine.reset] clears it with the graph. *)
let set_sticky_level l = ignore (cell sticky_name (l * Symbol.level_unit))

(** No sticky level (Fumola has none to call): the cell put at a level no symbol reaches. *)
let clear_sticky_level () = ignore (cell sticky_name max_int)

(* the sticky level now, in [Symbol.level]'s units; none set, a level no symbol reaches *)
let sticky_bound () = match peek (cell_at sticky_name : int cell) with Some h -> h | None -> max_int

let is_sticky s = Symbol.level s >= sticky_bound ()

(** The symbol an element with sticky symbol [s] gets: the first of [s(1)], [s(2)], .. below the sticky level. *)
let sticky_symbol s =
  if not (is_sticky s) then s
  else
    let rec go k =
      let d = Symbol.call s (Symbol.nat k) in
      if is_sticky d then go (k + 1) else d
    in
    go 1

(** Each element with a sticky symbol preceded by its placeholder (Fumola: [stickyInput]). *)
let sticky_input (a : (Symbol.t * 'x) array) =
  let sticky = sticky_bound () in
  Array.of_list
    (Array.fold_right (fun ((s, x) as e) acc -> if Symbol.level s >= sticky then e :: (sticky_symbol s, x) :: acc else e :: acc) a [])

let leaf_of symbol element = cell (Symbol.tag symbol "element") (if is_sticky symbol then Empty else Element (symbol, element))

(* ---- from a list (Fumola: fromList, fromListRec) *)

let rec from_list_rec (list, left, parent, nil) =
  match get list with
  | None -> (left, nil)
  | Some (c : _ List.list_cell) ->
      let level = Symbol.level c.symbol in
      if level_lte level parent then begin
        let right_left = leaf_of c.symbol c.element in
        let right, next = memo (Symbol.tag c.symbol "rec1") from_list_rec (c.next, right_left, Some level, nil) in
        let left2 = cell (Symbol.tag c.symbol "binary") (Binary { symbol = c.symbol; level; left; right }) in
        memo (Symbol.tag c.symbol "rec2") from_list_rec (next, left2, parent, nil)
      end
      else (left, list)

(** The level tree over a list (Fumola: [fromList]), each step a named thunk. *)
let from_list (l : 'x List.t) : 'x tree option =
  match l with
  | None -> None
  | Some c ->
      let nil : 'x List.t cell = cell (Symbol.text "(nilList)") None (* Fumola: `(nilList), a quoted symbol; here the text it prints as *) in
      Some (fst (from_list_rec (c.next, leaf_of c.symbol c.element, None, nil)))

(* ---- reductions (Fumola: reduceUp, reduce_) *)

(** Reduce a tree bottom-up (Fumola: [reduceUp]): each gap a thunk named by its symbol. *)
let rec reduce_up t empty element binary =
  match t with
  | Empty -> empty
  | Element (s, x) -> element s x
  | Binary { symbol; _ } -> memo symbol reduce_up_gap (t, empty, element, binary)

and reduce_up_gap (t, empty, element, binary) =
  match t with
  | Binary { symbol; left; right; _ } ->
      (* (the left side first, as Rust and Fumola evaluate arguments; OCaml's own order is right to left) *)
      let l = reduce_up (get left) empty element binary in
      let r = reduce_up (get right) empty element binary in
      binary symbol l r
  | _ -> assert false

(** Reduce a tree in a cell (Fumola: [reduce_]): each side of a gap a thunk, [recLeft(s)] and [recRight(s)]. *)
let rec reduce t empty element binary =
  match get t with
  | Empty -> empty
  | Element (s, x) -> element s x
  | Binary { symbol; left; right; _ } ->
      let l = memo (Symbol.call (Symbol.text "recLeft") symbol) reduce_side (left, empty, element, binary) in
      let r = memo (Symbol.call (Symbol.text "recRight") symbol) reduce_side (right, empty, element, binary) in
      binary symbol l r

and reduce_side (t, empty, element, binary) = reduce t empty element binary

let shape_one _ _ = (1, 1, 0)
let shape_add _ (a0, a1, _) (b0, b1, _) = (a0 + b0, 1 + max a1 b1, a0)

(** A tree's (leaves, depth, leaves left of the root) (Fumola: [treeShape]). *)
let tree_shape = function None -> (0, 0, 0) | Some r -> reduce r (0, 0, 0) shape_one shape_add

(* ---- chunks: the input cut at level K, each chunk sorted at a leaf, merged lazily a chunk at a time *)

type 'x in_chunk = (Symbol.t * 'x) array
(** a chunk of the input: (symbol, element) pairs, the cut between chunks falling at symbols of whole level K or above *)

type 'x out_chunk = ('x * Symbol.t) array
(** a chunk of sorted output: (element, symbol) pairs *)

(** One cell of a sorted chunk stream (Fumola: [ChunkCell<X>]): a chunk, its name (its first element's symbol), and
    the thunk that makes the rest only when forced. *)
type 'x chunk_cell = { chunk : 'x out_chunk; name : Symbol.t; next : 'x chunk_list thunk }

and 'x chunk_list = 'x chunk_cell option

let chunk_boundary s k = Symbol.level s >= k * Symbol.level_unit

(** The input cut into chunks at whole level [k] (Fumola: [chunkInput]); a placeholder's chunk is empty. *)
let chunk_input (a : (Symbol.t * 'x) array) k : (Symbol.t * 'x in_chunk) array =
  let n = Array.length a in
  (* (a boundary or a sticky symbol ends a chunk: a level at or above the lower of the two) *)
  let sticky = sticky_bound () in
  let cut = min sticky (k * Symbol.level_unit) in
  let out = ref [] and i = ref 0 in
  while !i < n do
    let s = fst a.(!i) in
    if Symbol.level s >= sticky then begin
      out := (s, [||]) :: !out;
      incr i
    end
    else begin
      let start = !i in
      incr i;
      while !i < n && Symbol.level (fst a.(!i)) < cut do
        incr i
      done;
      out := (s, Array.sub a start (!i - start)) :: !out
    end
  done;
  Array.of_list (Stdlib.List.rev !out)

let nil_chunks () = None

(* A stable sort by [le], as Fumola's sortByLe: equal elements keep their order. A merge sort between [a] and a copy
   of it, each level merging from one into the other; it calls [le] directly, once a comparison (Array.stable_sort
   would call a comparison closure that calls [le]). *)
let sort_by_le le (a : ('x * Symbol.t) array) =
  let rec merge src i mid j hi dst d =
    if i >= mid then Array.blit src j dst d (hi - j)
    else if j >= hi then Array.blit src i dst d (mid - i)
    else
      let x = Array.unsafe_get src i and y = Array.unsafe_get src j in
      if le (fst x) (fst y) then begin
        Array.unsafe_set dst d x;
        merge src (i + 1) mid j hi dst (d + 1)
      end
      else begin
        Array.unsafe_set dst d y;
        merge src i mid (j + 1) hi dst (d + 1)
      end
  in
  (* [dst.(lo .. hi - 1)] sorted in place, by insertion *)
  let insertion dst lo hi =
    for p = lo + 1 to hi - 1 do
      let e = Array.unsafe_get dst p in
      let q = ref (p - 1) in
      while !q >= lo && not (le (fst (Array.unsafe_get dst !q)) (fst e)) do
        Array.unsafe_set dst (!q + 1) (Array.unsafe_get dst !q);
        decr q
      done;
      Array.unsafe_set dst (!q + 1) e
    done
  in
  (* [src] and [dst] hold the same elements from [lo] to [hi - 1]; afterwards [dst] holds them sorted *)
  let rec sort src dst lo hi =
    if hi - lo <= 8 then insertion dst lo hi
    else begin
      let mid = (lo + hi) / 2 in
      sort dst src lo mid;
      sort dst src mid hi;
      merge src lo mid mid hi dst lo
    end
  in
  sort (Array.copy a) a 0 (Array.length a)

let leaf_sort (name, (elems : 'x in_chunk), nil, le) =
  Counters.add "chunkElements" (Array.length elems);
  Counters.inc "chunks";
  let keyed = Array.map (fun (s, x) -> (x, s)) elems in
  sort_by_le le keyed;
  Some { chunk = keyed; name; next = nil }

let leaf_sorted_by name elems nil le = memo (Symbol.call (Symbol.text "chunkSort") name) leaf_sort (name, elems, nil, le)

(* the [len] elements of [rev], the last first, as an array in order *)
let array_of_rev len rev =
  match rev with
  | [] -> [||]
  | last :: _ ->
      let a = Array.make len last in
      let rec fill i = function
        | [] -> a
        | e :: rest ->
            Array.unsafe_set a i e;
            fill (i - 1) rest
      in
      fill (len - 1) rev

(* Two sorted chunk streams merged a chunk at a time (Fumola: chunkMergeBy): when the next element starts a chunk (its
   symbol at level K or above), the chunk so far goes out and the rest of the merge becomes a thunk named by that
   element's symbol, run only when something forces it.

   The loop's state is its arguments: [xc] and [yc] the streams' current cells, [i] and [j] the places in their
   chunks, [acc] the chunk so far (the last element first) and [len] its length. It is the hottest loop of a repair,
   so it keeps no state in refs that a closure captures: each write to one was a store through the heap (and, for
   a pointer, a write barrier). *)
let rec chunk_merge_by (xc0, i0, yc0, j0, k, nil, le) =
  let bound = k * Symbol.level_unit in
  (* a chunk goes out. Its callers bump the counter first, then put the rest's thunk ([next]), as Fumola's chunkMerge:
     its poke and the thunk's put are logged in that order *)
  let emit acc len next =
    let chunk = array_of_rev len acc in
    Some { chunk; name = snd chunk.(0); next }
  in
  let rec loop xc i yc j acc len =
    match (xc, yc) with
    | None, None ->
        if len = 0 then None
        else begin
          Counters.add "chunkMerged" len;
          emit acc len nil
        end
    | _ ->
        let from_x =
          match (xc, yc) with Some x, Some y -> le (fst x.chunk.(i)) (fst y.chunk.(j)) | Some _, None -> true | None, _ -> false
        in
        let cc = match if from_x then xc else yc with Some cc -> cc | None -> assert false in
        let p = if from_x then i else j in
        let e = cc.chunk.(p) in
        if len > 0 && Symbol.level (snd e) >= bound then begin
          Counters.add "chunkMerged" len;
          emit acc len (thunk (snd e) chunk_merge_by (xc, i, yc, j, k, nil, le))
        end
        else begin
          let acc = e :: acc in
          let len = len + 1 in
          (* (Fumola's chunkAdvance: the next element of a chunk, or the next cell, forced) *)
          if p + 1 < Array.length cc.chunk then if from_x then loop xc (p + 1) yc j acc len else loop xc i yc (p + 1) acc len
          else
            let rest = force cc.next in
            if from_x then loop rest 0 yc j acc len else loop xc i rest 0 acc len
        end
  in
  loop xc0 i0 yc0 j0 [] 0

let chunk_count (xs : _ List.t) =
  let rec go n = function None -> n | Some (c : _ List.list_cell) -> go (n + 1) (get c.next) in
  go 0 xs

(* the cut of a run of n >= 2 cells: the highest symbol level among positions n/3 to n - n/3, ties to the later; it
   reads no cell past that window *)
let balanced_cut (next : 'x List.t cell) (first : Symbol.t) n =
  let t = n / 3 in
  let lo = if t < 1 then 1 else t and hi = if t < 1 then n - 1 else n - t in
  let best = ref None in
  let rec go cur i =
    if i <= hi then
      match cur with
      | None -> ()
      | Some (d : _ List.list_cell) ->
          if i >= lo then begin
            let l = Symbol.level d.symbol in
            match !best with
            | Some (_, _, _, bl) when l < bl -> ()
            | _ -> best := Some (i, cur, d.symbol, l)
          end;
          if i + 1 <= hi then go (get d.next) (i + 1)
  in
  go (get next) 1;
  match !best with Some (b, c, s, _) -> (b, c, s) | None -> (lo, get next, first)

let rec balanced_chunk_run ((xs : 'x in_chunk List.t), n, k, le, nil) =
  match xs with
  | None -> None
  | Some c ->
      if n <= 1 then if Array.length c.element = 0 then None else leaf_sorted_by c.symbol c.element nil le
      else
        let best, best_cell, cut = balanced_cut c.next c.symbol n in
        let left = memo (Symbol.call cut (Symbol.text "CL")) balanced_chunk_run (xs, best, k, le, nil) in
        (* (the thunk holds n and best, as Fumola's closure does: its body computes n - best) *)
        let right = memo (Symbol.call cut (Symbol.text "CR")) balanced_chunk_run_right (best_cell, n, best, k, le, nil) in
        within_space (Symbol.call (Symbol.text "cmerge") cut) (fun () -> chunk_merge_by (left, 0, right, 0, k, nil, le))

and balanced_chunk_run_right (cell, n, best, k, le, nil) = balanced_chunk_run (cell, n - best, k, le, nil)

let balanced_result (head, k, le, nil) =
  let xs = get head in
  balanced_chunk_run (xs, chunk_count xs, k, le, nil)

(** The chunked merge sort with the balanced cut (Fumola: [balancedChunkSortBy_], report 88's best practice): a list
    of input chunks divided at the highest-level gap in the middle third of each run, leaves sorted, sides merged
    lazily. [le a b] when [a] may come before [b]; the sort is stable. *)
let balanced_chunk_sort_by (head : 'x in_chunk List.t cell) k (le : 'x -> 'x -> bool) : 'x chunk_list thunk =
  let nil = thunk (Symbol.text "(nilChunks)") nil_chunks () (* Fumola: `(nilChunks) *) in
  thunk (Symbol.text "balancedChunkResult") balanced_result (head, k, le, nil)

(* ---- the output as a level tree, and the demand (report 92, section 2.2) *)

let out_leaf symbol chunk = cell (Symbol.tag symbol "oelement") (Element (symbol, chunk))

let rec chunk_tree_rec ((c : 'x chunk_list), left, parent) =
  match c with
  | None -> (left, None)
  | Some cl ->
      let level = Symbol.level cl.name in
      if level_lte level parent then begin
        let right_left = out_leaf cl.name cl.chunk in
        (* (the rest forced inside the thunk, as Fumola's force (symbol-`orec1 := thunk { chunkTreeRec(force(cell.next), ..) })) *)
        let right, next = memo (Symbol.tag cl.name "orec1") chunk_tree_rec_rest (cl, right_left, Some level) in
        let left2 = cell (Symbol.tag cl.name "obinary") (Binary { symbol = cl.name; level; left; right }) in
        memo (Symbol.tag cl.name "orec2") chunk_tree_rec (next, left2, parent)
      end
      else (left, c)

(* (the whole cell, as Fumola's closure holds `cell`: its body forces cell.next) *)
and chunk_tree_rec_rest ((cl : 'x chunk_cell), left, parent) = chunk_tree_rec (force cl.next, left, parent)

(** The level tree over a sorted chunk stream up to its first chunk (after the first) whose symbol's level is above
    [l] (Fumola: [chunkStreamTreeUpToLevel]); [None] for the whole stream (Fumola: [chunkStreamTree]). *)
let chunk_stream_tree_up_to ?level (c : 'x chunk_list) : 'x out_chunk tree option =
  match c with
  | None -> None
  | Some c0 ->
      (* (left to right, as Rust and Fumola evaluate: the rest forced, then the first leaf put; OCaml's own order for a
         tuple's parts is right to left) *)
      let rest = force c0.next in
      let leaf = out_leaf c0.name c0.chunk in
      Some (fst (chunk_tree_rec (rest, leaf, level)))

let chunk_stream_tree c = chunk_stream_tree_up_to c

(** How much of the sorted output a program asks for (Fumola: [Demand]). *)
type demand =
  | One  (** the first chunk alone *)
  | All  (** all of it *)
  | Fraction of float  (** about this fraction of the chunks *)
  | Count of int  (** about this many chunks *)

(** The whole level a demand stops above (Fumola: [demandLevel]): about [2^(L - k + 1)] chunks come before the first
    above level L, so a count or a fraction (of [total] chunks) takes the L that makes that about the number asked
    for, rounded up to a power of two. [None] for [One] and [All]. *)
let demand_level d total k =
  let bound_for m =
    let m = max m 1 in
    let rec go j p = if p < m then go (j + 1) (p * 2) else j in
    max 0 (k + go 0 1 - 1)
  in
  match d with
  | One | All -> None
  | Count m -> Some (bound_for m)
  | Fraction f -> Some (bound_for (int_of_float (Float.of_int total *. f)))

(** The level tree over what a demand asks for (Fumola: [chunkStreamTreeDemand]): the first chunk alone, the whole
    stream, or the stream up to its first chunk above the demand's level. Where it stops depends only on the chunks'
    own symbols, so no step carries a count an edit could change. *)
let chunk_stream_tree_demand (c : 'x chunk_list) d total k =
  match d with
  | One -> Option.map (fun cl -> out_leaf cl.name cl.chunk) c
  | _ -> (
      match demand_level d total k with
      | None -> chunk_stream_tree c
      | Some l -> chunk_stream_tree_up_to ~level:(((l + 1) * Symbol.level_unit) - 1) c)

(** The elements of an output tree, in order (Fumola: [chunkTreeVals]), each cell read. *)
let chunk_tree_vals (t : 'x out_chunk tree option) : 'x array =
  let acc = ref [] in
  let rec walk t =
    match get t with
    | Empty -> ()
    | Element (_, chunk) -> acc := chunk :: !acc
    | Binary { left; right; _ } ->
        walk left;
        walk right
  in
  Option.iter walk t;
  Array.concat (Stdlib.List.rev_map (Array.map fst) !acc)

(* ---- the edit (Fumola: chunkRemove) *)

(** Remove the element with symbol [s] from a list of input chunks (Fumola: [chunkRemove]): from its chunk; if it
    began the chunk, the rest joins the chunk before (unless that is a placeholder's), or the chunk is renamed for its
    next element. O(position) cells read. *)
let chunk_remove (head : 'x in_chunk List.t cell) (s : Symbol.t) =
  let rec go (ed : _ List.editor) prev =
    match get ed.cursor with
    | None -> ()
    | Some (c : _ List.list_cell) ->
        if Symbol.equal c.symbol s then begin
          let len = Array.length c.element in
          let rest = if len = 0 then [||] else Array.sub c.element 1 (len - 1) in
          match prev with
          | Some (p : _ List.editor) when not (is_sticky (Option.get (get p.cursor)).symbol) ->
              let pc = Option.get (get p.cursor) in
              List.replace p (Array.append pc.element rest);
              List.remove ed
          | _ ->
              if Array.length rest = 0 then List.remove ed
              else put ed.cursor (Some { List.element = rest; symbol = fst rest.(0); next = c.next })
        end
        else if Array.exists (fun (t, _) -> Symbol.equal t s) c.element then
          List.replace ed (Array.of_list (Stdlib.List.filter (fun (t, _) -> not (Symbol.equal t s)) (Array.to_list c.element)))
        else go (Option.get (List.next ed)) (Some ed)
  in
  go (List.cursor head) None
