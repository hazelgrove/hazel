type 'e t = 'e [@@deriving show { with_path = false }, sexp, yojson, eq]

let of_exp ~is_deferral e = if is_deferral e then None else Some e
let map f e = f e
let fold f e acc = f e acc
let exp e = e
