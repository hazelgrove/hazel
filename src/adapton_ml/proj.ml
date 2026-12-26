(* Projections: the part of a value an edge depends on.

   A program often reads a cell or forces a thunk only to take one part of what it holds: E[get c] where E is [ ].field,
   [ ].1, [ ].(i), or a lookup by key. A projected get or force records that projection on its edge, with the projected
   value it saw. When the cell changes, signaling applies the projection to the new value and marks the edge only if the
   part it saw changed (a more precise eager cutoff); when a repair checks a force edge, it compares the projected
   results. Without a projection (the empty path) an edge depends on the whole value, as before.

   A projection is data, not a closure, so that the same projection can be written down in each language's
   implementation and in the standard (Adapton/adapton-consensus): a path of steps, applied left to right, each step a
   component by position, an array element, the value under a key in an association list, or several projections at
   once (nested), giving a tuple of their parts. *)

type t = step list

and step =
  | Field of int  (** a record field, tuple component or constructor argument, by position from 0: [.i] *)
  | Index of int  (** an array element: [[i]] *)
  | Key of Obj.t  (** in an association list, the value paired with the first equal key, as an option: [{k}] *)
  | Pick of t list  (** several projections of the same value, their parts as a tuple: [(p, q)] *)

let field i = Field i
let index i = Index i
let key (k : 'k) = Key (Obj.repr k)
let pick ps = Pick ps
let none : t = []

let same (a : Obj.t) (b : Obj.t) = a == b || (try compare a b = 0 with Invalid_argument _ -> false)

(* a block whose fields are values (not a string, a float array or an abstract block) *)
let scannable v = Obj.is_block v && Obj.tag v < Obj.no_scan_tag

let component v i =
  if scannable v && i >= 0 && i < Obj.size v then Some (Obj.field v i)
  else if Obj.is_block v && Obj.tag v = Obj.double_array_tag && i >= 0 && i < Obj.size v then
    Some (Obj.repr (Obj.double_field v i))
  else None

(* [Key k] on an OCaml list of pairs: [Some v] for the first [(k', v)] with [k'] equal to [k], [None] if none *)
let rec assoc k l =
  if Obj.is_int l then Some (Obj.repr None)
  else
    match (component l 0, component l 1) with
    | Some pair, Some rest -> (
        match (component pair 0, component pair 1) with
        | Some k', Some v -> if same k k' then Some (Obj.repr (Some v)) else assoc k rest
        | _ -> None)
    | _ -> None

(** The projected part of a value, or [None] when the value does not have the shape the projection expects (a field
    past the end, a constant constructor where a block was): then the part counts as changed. *)
let rec apply (p : t) (v : Obj.t) : Obj.t option =
  match p with
  | [] -> Some v
  | [ s ] -> step s v
  | s :: rest -> ( match step s v with None -> None | Some x -> apply rest x)
(* (no [Option.bind (step s v) (apply rest)]: its partial application was a closure allocated at every step of every
   projected get) *)

and step s v =
  match s with
  | Field i | Index i -> component v i
  | Key k -> assoc k v
  | Pick ps ->
      let parts = Stdlib.List.map (fun p -> apply p v) ps in
      if Stdlib.List.exists Option.is_none parts then None
      else begin
        let n = Stdlib.List.length parts in
        if n = 0 then Some (Obj.repr ())
        else
          let b = Obj.new_block 0 n in
          Stdlib.List.iteri (fun i x -> Obj.set_field b i (Option.get x)) parts;
          Some b
      end

(** The projection as text: [.1], [[3]], [{k}], [(p, q)], one after another; the empty path is [""]. *)
let rec to_string ?(show = fun (_ : Obj.t) -> "?") (p : t) =
  String.concat ""
    (Stdlib.List.map
       (function
         | Field i -> "." ^ string_of_int i
         | Index i -> "[" ^ string_of_int i ^ "]"
         | Key k -> "{" ^ show k ^ "}"
         | Pick ps -> "(" ^ String.concat ", " (Stdlib.List.map (to_string ~show) ps) ^ ")")
       p)
