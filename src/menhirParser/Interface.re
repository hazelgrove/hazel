open Lexing;
let column_num = (pos: position) => {
  pos.pos_cnum - pos.pos_bol - 1;
};

let string_of_pos = (pos: position) => {
  let l = string_of_int(pos.pos_lnum);
  let c = string_of_int(column_num(pos) + 1);
  "line " ++ l ++ ", column " ++ c;
};

let parse = (f, token, lexbuf) =>
  try(f(token, lexbuf)) {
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

let parse_program = s => {
  Lexer.reset();
  parse(Parser.program, Lexer.token, Lexing.from_string(s));
};

let parse_lexed_program = tokens => {
  let rest = ref(tokens);
  /* The parser reads the buffer only for the place of an error. */
  let token = lexbuf =>
    switch (rest^) {
    | [] => Parser.EOF
    | [(token, stop), ...tl] =>
      rest := tl;
      lexbuf.lex_curr_p = stop;
      token;
    };
  parse(Parser.program, token, Lexing.from_string(""));
};
