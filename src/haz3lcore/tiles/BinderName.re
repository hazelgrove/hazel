open Language;

/* A path addresses the whole binding, even when several names are
   bound together. Only bound variables contribute, never field labels
   or the parameters of a function definition. */
let pat = p =>
  switch (Pat.bound_vars(p)) {
  | [] => None
  | [x] => Some(x)
  | names => Some("(" ++ String.concat(~sep=", ", names) ++ ")")
  };

let tpat = p => Option.map(TPat.head_name_of(p), ~f=TyVar.written);
let mpat = MPat.name;
