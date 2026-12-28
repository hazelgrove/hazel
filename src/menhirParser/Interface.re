open Lexing;
let column_num = (pos: position) => {
  pos.pos_cnum - pos.pos_bol - 1;
};

let string_of_pos = (pos: position) => {
  let l = string_of_int(pos.pos_lnum);
  let c = string_of_int(column_num(pos) + 1);
  "line " ++ l ++ ", column " ++ c;
};

let parse = (~is_potential_token, f, s) => {
  Lexer.reset();
  let lexbuf = Lexing.from_string(s);
  try(f(Lexer.token(~is_potential_token), lexbuf)) {
  | Parser.Error
  | Stdlib.Parsing.Parse_error =>
    raise(
      Failure(
        "Exception "
        ++ Exn.to_string(Parser.Error)
        ++ " at: "
        ++ string_of_pos(lexbuf.lex_curr_p),
      ),
    )
  };
};

let parse_program = (~is_potential_token, s) =>
  parse(~is_potential_token, Parser.program, s);
