open Util;

/* The name a function is shown with: the variable it is bound to, marked
   when the binding is recursive (`f+`), or a type function's name with the
   type it was applied to (`f@<Int>`, the type as printed). */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type t =
  | Named(Var.t)
  | Recursive(Var.t)
  | Instantiated(t, string);

let rec to_string: t => string =
  fun
  | Named(x) => Var.to_string(x)
  | Recursive(x) => Var.to_string(x) ++ "+"
  | Instantiated(f, ty) => to_string(f) ++ "@<" ++ ty ++ ">";
