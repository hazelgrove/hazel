type t = Var.t [@@deriving show { with_path = false }, eq]

let of_var x =
  let unprimed =
    Base.String.rstrip (Var.to_string x) ~drop:(fun c -> Base.Char.equal c '\'')
  in
  if Token.is_ctr unprimed then None else Some x

let of_string s = Base.Option.bind (Var.of_string s) ~f:of_var

let of_literal s =
  match of_var (Var.of_literal s) with
  | Some x -> x
  | None -> failwith ("WrittenVar.of_literal: a capitalized name: " ^ s)

let to_var x = x
let sexp_of_t = Var.sexp_of_t

let t_of_sexp sexp =
  match of_var (Var.t_of_sexp sexp) with
  | Some x -> x
  | None -> Sexplib.Conv.of_sexp_error "a capitalized name" sexp

let yojson_of_t = Var.yojson_of_t

let t_of_yojson json =
  match of_var (Var.t_of_yojson json) with
  | Some x -> x
  | None ->
      raise
        (Ppx_yojson_conv_lib.Yojson_conv.Of_yojson_error
           (Failure "a capitalized name", json))

let to_string = Var.to_string
