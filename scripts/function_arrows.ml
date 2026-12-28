(* Run against the pre-change editor. Match each token to the source, so
   even whitespace represented by grout never has to be printed back. *)
open Core
open Haz3lcore

let second_shard (piece : Piece.t) =
  match piece with
  | Tile { form = Compound (Fun | Fix | TypFun); shards = [ 1 ]; _ } -> true
  | Tile _ when not (Piece.is_case_rule piece) ->
      if Option.exists (Piece.token_of piece) ~f:(String.equal "=>") then
        failwith "already converted or derivation";
      false
  | _ -> false

let positions source seg =
  let at = ref 0 and changes = ref [] in
  let rec spaces () =
    while !at < String.length source && Char.is_whitespace source.[!at] do
      incr at
    done;
    List.iter [ Token.implicit_hole_marker; Token.concave_hole_marker ]
      ~f:(fun marker ->
        if String.is_substring_at source ~pos:!at ~substring:marker then (
          at := !at + String.length marker;
          spaces ()))
  in
  let rec visit (piece : Piece.t) =
    match piece with
    | Tile { children = _ :: _; _ } ->
        List.iter (Piece.disassemble piece) ~f:visit
    | Grout _ -> ()
    | _ ->
        let token = Option.value_exn (Piece.token_of piece) in
        if
          not
            (String.for_all token ~f:Char.is_whitespace
            || Token.is_implicit_hole_marker token
            || Token.is_concave_hole_marker token)
        then (
          spaces ();
          if not (String.is_substring_at source ~pos:!at ~substring:token) then
            failwith "token mismatch";
          if second_shard piece then changes := !at :: !changes;
          at := !at + String.length token)
  in
  List.iter seg ~f:visit;
  spaces ();
  if !at <> String.length source then failwith "unmatched suffix";
  List.rev !changes

let convert source =
  try
    (* Read projector applications as ordinary applications. Otherwise the
       editor consumes the trigger, its parentheses and sometimes its body.
       This preserves byte offsets and keeps the argument delimited. *)
    let source = String.substr_replace_all source ~pattern:"^^" ~with_:"zz" in
    let root = Sort.Exp in
    let seg =
      match FastParse.of_text ~root source with
      | Some seg -> seg
      | None -> Option.value_exn (Parser.to_segment ~root source)
    in
    if not (List.is_empty (Segment.incomplete_tiles_deep seg)) then
      failwith "unfinished form";
    positions source seg |> List.map ~f:Int.to_string |> String.concat ~sep:","
  with
  | Failure reason -> "?" ^ reason
  | _ -> "?unreadable"

let () =
  let inputs = In_channel.read_all (Sys.get_argv ()).(1) in
  let answers = String.split inputs ~on:'\000' |> List.map ~f:convert in
  Out_channel.write_all
    (Sys.get_argv ()).(2)
    ~data:(String.concat answers ~sep:"\000")
