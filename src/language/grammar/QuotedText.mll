{
open Lexing
let block_bytes = ref 0

type block_result =
  | Matched of int
  | Unmatched of int

type pairs = {
  mutable scanned: (int, block_result) Stdlib.Hashtbl.t option;
}

let pairs () = { scanned = None }

type opener = {
  pos: int;
  d0: int;
  mutable first_depth: int;
}

type frame = {
  d0: int;
  mutable openers: opener list;
}

let record_failed p stack completed =
  let has_extra =
    not (List.is_empty completed)
    || (match stack with
        | [] -> false
        | [root] ->
          (match root.openers with
           | [] | [_] -> false
           | _ :: _ :: _ -> true)
        | _ :: _ :: _ -> true)
  in
  if has_extra then begin
    let table =
      match p.scanned with
      | Some table -> table
      | None ->
        let table = Stdlib.Hashtbl.create 32 in
        p.scanned <- Some table;
        table
    in
    List.iter completed ~f:(fun (pos, stop) ->
      Stdlib.Hashtbl.replace table pos (Matched stop));
    List.iter stack ~f:(fun frame ->
      List.iter frame.openers ~f:(fun op ->
        Stdlib.Hashtbl.replace table op.pos (Unmatched (op.first_depth - op.d0))))
  end

(* A quote byte followed by non-ASCII bytes can start a wide grapheme cluster
   that the typing parser does not treat as a delimiter. Scan only until the
   next ASCII byte so the check is O(cluster) and ASCII pays one byte test. *)
let wide_quote_prefix (lexbuf : Lexing.lexbuf) pos =
  let next = pos + 1 in
  if next < lexbuf.lex_buffer_len
     && Char.to_int (Bytes.get lexbuf.lex_buffer next) >= 128
  then begin
    let i = ref next in
    while
      !i < lexbuf.lex_buffer_len
      && Char.to_int (Bytes.get lexbuf.lex_buffer !i) >= 128
    do
      incr i
    done;
    let chunk = Bytes.To_string.sub lexbuf.lex_buffer ~pos ~len:(!i - pos) in
    let first, _ = Util.Unicode.split_nth chunk 1 in
    if Util.Unicode.Width.is_wide_cluster first then Some first else None
  end else
    None
}

(* Only raw pairs count inside a block. Remember the depth at the first
   line break for the proposed completion if the outer block never closes.
   When a search reaches EOF, every opener seen in the scan shares the same
   suffix tokenization, so record all their outcomes once. *)
rule scan depth stack on_line completed = parse
  | "#(" {
      let op = { pos = lexbuf.lex_curr_pos; d0 = depth; first_depth = 0 } in
      let frame = { d0 = depth; openers = [op] } in
      scan (depth + 1) (frame :: stack) (op :: on_line) completed lexbuf
    }
  | ")#" {
      match depth, stack with
      | 1, _ -> None
      | _, top :: (cur_top :: _ as rest) ->
          let stop = lexbuf.lex_curr_pos in
          let completed =
            List.fold top.openers ~init:completed ~f:(fun acc op ->
              (op.pos, stop) :: acc)
          in
          let depth = depth - 1 in
          (* A raw ")#(" overlaps: the outer scan consumed ")#", so a fresh
             search starting at its "#(" would begin right after "(" with the
             same alignment as cur_top and close at the same ")#". *)
          if lexbuf.lex_eof_reached
             && lexbuf.lex_curr_pos < lexbuf.lex_buffer_len
             && Char.equal (Bytes.get lexbuf.lex_buffer lexbuf.lex_curr_pos) '('
          then begin
            lexbuf.lex_curr_pos <- lexbuf.lex_curr_pos + 1;
            let alias =
              { pos = lexbuf.lex_curr_pos; d0 = cur_top.d0; first_depth = 0 }
            in
            cur_top.openers <- alias :: cur_top.openers;
            scan depth rest (alias :: on_line) completed lexbuf
          end else
            scan depth rest on_line completed lexbuf
      | _, ([] | [_]) ->
          (* Unreachable: depth equals List.length stack, and depth > 1 here. *)
          None
    }
  | ['\n' '\r'] {
      List.iter on_line ~f:(fun op -> op.first_depth <- depth);
      scan depth stack [] completed lexbuf
    }
  | eof {
      List.iter on_line ~f:(fun op -> op.first_depth <- depth);
      Some (stack, completed)
    }
  | _ { scan depth stack on_line completed lexbuf }

and line = parse
  | [^ '\n' '\r']* { Lexing.lexeme lexbuf }

and after_hash_raw pairs = parse
  | '(' {
      let cached =
        match pairs with
        | Some { scanned = Some table } when lexbuf.lex_eof_reached ->
            Stdlib.Hashtbl.find_opt table lexbuf.lex_curr_pos
        | Some { scanned = Some _ | None } | None -> None
      in
      match cached with
      | Some (Matched stop) ->
          lexbuf.lex_curr_pos <- stop;
          lexbuf.lex_curr_p <-
            { lexbuf.lex_curr_p with pos_cnum = lexbuf.lex_abs_pos + stop };
          (Lexing.lexeme lexbuf, 0)
      | Some (Unmatched missing) ->
          ("(" ^ line lexbuf, missing)
      | None ->
          (* Both readers scan strings. Speculate on a copy of the cursor so
             an unmatched opener never consumes the next line. *)
          let probe = {lexbuf with lex_curr_pos = lexbuf.lex_curr_pos} in
          let root = { pos = lexbuf.lex_curr_pos; d0 = 0; first_depth = 0 } in
          let result =
            scan 1 [{ d0 = 0; openers = [root] }] [root] [] probe
          in
          block_bytes := !block_bytes + probe.lex_curr_pos - lexbuf.lex_curr_pos;
          match result with
          | None ->
              lexbuf.lex_curr_pos <- probe.lex_curr_pos;
              lexbuf.lex_curr_p <- probe.lex_curr_p;
              (Lexing.lexeme lexbuf, 0)
          | Some (stack, completed) ->
              (match pairs with
               | Some p when lexbuf.lex_eof_reached ->
                   record_failed p stack completed
               | Some _ | None -> ());
              ("(" ^ line lexbuf, root.first_depth)
    }
  | "" { (line lexbuf, 0) }

and dquote = parse
  | [^ '"']* '"' {
      let close = lexbuf.lex_curr_pos - 1 in
      match wide_quote_prefix lexbuf close with
      | Some _ -> None
      | None -> Some (Lexing.lexeme lexbuf)
    }
  | "" { None }

and bquote = parse
  | [^ '`']* '`' {
      let close = lexbuf.lex_curr_pos - 1 in
      match wide_quote_prefix lexbuf close with
      | Some _ -> None
      | None -> Some (Lexing.lexeme lexbuf)
    }
  | "" { None }

and next_raw pairs = parse
  | '#' { "#" ^ fst (after_hash_raw pairs lexbuf) }
  | '"' {
      let start = lexbuf.lex_start_pos in
      match wide_quote_prefix lexbuf start with
      | Some cluster ->
          let stop = start + String.length cluster in
          lexbuf.lex_curr_pos <- stop;
          lexbuf.lex_curr_p <-
            { lexbuf.lex_curr_p with pos_cnum = lexbuf.lex_abs_pos + stop };
          cluster
      | None ->
          let saved_start_p = lexbuf.lex_start_p in
          let saved_pos = lexbuf.lex_curr_pos in
          let saved_p = lexbuf.lex_curr_p in
          let result =
            match dquote lexbuf with
            | Some tail -> "\"" ^ tail
            | None ->
                lexbuf.lex_curr_pos <- saved_pos;
                lexbuf.lex_curr_p <- saved_p;
                "\""
          in
          lexbuf.lex_start_pos <- start;
          lexbuf.lex_start_p <- saved_start_p;
          result
    }
  | '`' {
      let start = lexbuf.lex_start_pos in
      match wide_quote_prefix lexbuf start with
      | Some cluster ->
          let stop = start + String.length cluster in
          lexbuf.lex_curr_pos <- stop;
          lexbuf.lex_curr_p <-
            { lexbuf.lex_curr_p with pos_cnum = lexbuf.lex_abs_pos + stop };
          cluster
      | None ->
          let saved_start_p = lexbuf.lex_start_p in
          let saved_pos = lexbuf.lex_curr_pos in
          let saved_p = lexbuf.lex_curr_p in
          let result =
            match bquote lexbuf with
            | Some tail -> "`" ^ tail
            | None ->
                lexbuf.lex_curr_pos <- saved_pos;
                lexbuf.lex_curr_p <- saved_p;
                "`"
          in
          lexbuf.lex_start_pos <- start;
          lexbuf.lex_start_p <- saved_start_p;
          result
    }
  | ([' ' '\t' '\n' '\r']
  | [^ '#' '"' '`' ' ' '\t' '\n' '\r']+)
    { Lexing.lexeme lexbuf }
  | eof { "" }

{
let after_hash ?pairs lexbuf = after_hash_raw pairs lexbuf
let next ?pairs lexbuf = next_raw pairs lexbuf
let has_hash text = String.contains text '#'

(* A one-byte gap between tokens is already one piece, even a lone
   opening hash. No need to start a lexer for each space. *)
let split text =
  if String.length text = 1 then [text] else
  let lexbuf = Lexing.from_string text in
  let p = Some (pairs ()) in
  let rec go rev =
    match next_raw p lexbuf with
    | "" -> List.rev rev
    (* The editor keeps a bare quote on its own when cutting an
       existing run. On input it opens a literal for the remaining
       keystrokes, so keep that text together as before. *)
    | "\"" | "`" ->
        let i = Lexing.lexeme_start lexbuf in
        List.rev (String.drop_prefix text i :: rev)
    | piece -> go (piece :: rev)
  in
  go []
}
