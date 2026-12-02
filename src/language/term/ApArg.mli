(* An application's argument as written: any expression but a stray `_`.
   Written as an argument, `_` makes the application a deferral
   (DeferredAp), so an application whose argument is `_` is not a term
   anyone can write; it is built only by [of_exp], which refuses one. *)
type 'e t = private 'e [@@deriving show { with_path = false }, sexp, yojson, eq]

(* None for a deferral: [is_deferral] says which expressions are `_` *)
val of_exp : is_deferral:('e -> bool) -> 'e -> 'e t option

(* The argument's parts mapped, each in place: an annotation, a subterm at
   its own position. The argument keeps its form. *)
val map : ('a -> 'b) -> 'a t -> 'b t
val fold : ('e -> 'acc -> 'acc) -> 'e t -> 'acc -> 'acc

(* The expression *)
val exp : 'e t -> 'e
