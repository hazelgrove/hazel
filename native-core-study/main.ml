open Numbers

let unhex s =
  String.init (String.length s / 2) ~f:(fun i ->
    Char.of_int_exn (Int.of_string ("0x" ^ String.sub s ~pos:(2*i) ~len:2)))

let lines path =
  In_channel.read_lines path |> List.map ~f:(String.split ~on:'\t')

let programs file =
  List.map (lines file) ~f:(function
    | [name;s] -> name, unhex s
    | _ -> failwith file)

let tokens s =
  let flags = List.map Token.predicates ~f:(fun f -> if f s then "1" else "0") in
  let open StringUtil in
  let outputs = List.map [unix_linebreaks; escape_linebreaks; unescape_linebreaks;
      trim_leading; sanitize_filename; sanitize_for_string_expression; sanitize_for_label]
      ~f:(fun f -> sprintf "%S" (f s)) in
  let clusters = Sexp.to_string (List.sexp_of_t String.sexp_of_t (Unicode.to_list s)) in
  row (flags @ outputs @ [sprintf "%S" clusters])

let regex p s i =
  let module H = HazelString in
  let supported f = try f () with Invalid_argument _ -> "unsupported" in
  row [supported (fun () -> optional Bool.to_string (H.matches p s));
       supported (fun () -> optional (sprintf "%S") (H.replace p s "$1$&"));
       supported (fun () -> optional Int.to_string (H.search p s i))]

let run action args =
  match action, args with
  | "tokens", [_;s] -> tokens (unhex s)
  | "hand", [_;s] -> row (List.map (Hand.check (unhex s)) ~f:(fun b -> if b then "1" else "0"))
  | "open", [p;s;n] -> regex (unhex p) (unhex s) (Int.of_string n)
  | "small", [p;s;n] -> Small.run (unhex p) (unhex s) (Int.of_string n)
  | "big", [a;b] -> bigint a b
  | "read", [s] ->
      let s = unhex s in
      row [optional show (Bigint.of_string_opt s); optional bits (float_of_string_opt s);
           optional Int.to_string (int_of_string_opt s)]
  | "float", [a;b] -> fp a b
  | "math", [a] -> math a
  | _ -> failwith action

let () =
  match Array.to_list Stdlib.Sys.argv with
  | [_] ->
      let _ = Result.ok_or_failwith (Result.map_error (Parser_work.parse (ref 0) "1 + 2") ~f:Int.to_string) in
      printf "parse OK %b %s\n" (Token.is_var "é") (Atom.string_of_float 1.25)
  | [_;"machine"] -> machine ()
  | [_;"memo"] -> Memo.run ()
  | [_;"depth";task;n] -> Depth.run task (Int.of_string n)
  | [_;"lex";file] -> Parser_work.lex (programs file)
  | [_;"parse";file] -> Parser_work.check (programs file)
  | [_;"bench";file;n] -> Parser_work.bench (Int.of_string n) (programs file)
  | [_;action;file] -> List.iter (lines file) ~f:(run action)
  | _ -> failwith "bad arguments"
