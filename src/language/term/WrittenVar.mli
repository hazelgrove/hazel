(* A variable as written: a name Token.is_var accepts. Var also admits a
   capitalized name, for the module binders elaboration makes; written, a
   capitalized name is a constructor or a module, never a variable. *)
type t = private Var.t [@@deriving show { with_path = false }, sexp, yojson, eq]

(* None for a capitalized name *)
val of_var : Var.t -> t option

(* None for a string that is not a variable's name, or is capitalized *)
val of_string : string -> t option

(* For a name written in OCaml source: raises on a capitalized one *)
val of_literal : string -> t
val to_var : t -> Var.t

(* The name *)
val to_string : t -> string
