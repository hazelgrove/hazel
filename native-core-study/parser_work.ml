let parse calls s =
  Lexer.reset ();
  let lexer b = incr calls; Lexer.raw_token b in
  let b = Lexing.from_string s in
  match Parser.program lexer b with
  | t -> Ok t
  | exception (Parser.Error | Stdlib.Parsing.Parse_error | Failure _) ->
      Error (Lexing.lexeme_start b)

let check programs =
  List.iter programs ~f:(fun (file,s) ->
    let n = ref 0 in
    let answer = match parse n s with
      | Ok t -> "ok " ^ Sexp.to_string (AST.sexp_of_exp t)
      | Error pos -> "error at " ^ Int.to_string pos
    in
    printf "%s\t%d\t%S\n" file !n answer)

(* Extract boundaries for the fixed-pattern run even when the parser gives up. *)
let lex programs =
  List.iter programs ~f:(fun (file,s) ->
    Lexer.reset ();
    let buf = Lexing.from_string s in
    let rec loop () =
      let token = try Some (Lexer.raw_token buf) with Failure _ -> None in
      match token with
      | Some Parser.EOF -> ()
      | _ ->
          let start = Lexing.lexeme_start buf and stop = Lexing.lexeme_end buf in
          if stop <= start then failwith "lexer did not advance";
          printf "%s\t%d\t%d\t%b\n" file start stop (Option.is_some token);
          loop ()
    in loop ())

let bench cycles programs =
  let run rounds =
    let calls, ok, bad = ref 0, ref 0, ref 0 in
    for _ = 1 to rounds do
      List.iter programs ~f:(fun (_, s) ->
        match parse calls s with Ok _ -> incr ok | Error _ -> incr bad)
    done;
    !calls, !ok, !bad
  in
  ignore (run 5 : int * int * int);
  let start = UnixLabels.gettimeofday () in
  let calls, ok, bad = run cycles in
  let dt = UnixLabels.gettimeofday () -. start in
  printf "%d rounds %d calls %d ok %d rejected %.6f s\n" cycles calls ok bad dt
