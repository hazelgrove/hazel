val is_ident_char : char -> bool
(** ASCII identifier continuation in either language. *)

val code_of : reason:bool -> string -> string
(** Blank comments and literal contents without moving the surrounding code. *)
