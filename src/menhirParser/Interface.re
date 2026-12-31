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

let parse_program = (~is_potential_token, s) => {
  Lexer.reset();
  parse(
    Parser.program,
    Lexer.token(~is_potential_token),
    Lexing.from_string(s),
  );
};

type located_token = (Parser.token, Lexing.position, Lexing.position);

let parse_lexed_program = (tokens: list(located_token)) => {
  let rest = ref(tokens);
  /* The grammar reads start offsets for concave holes and both offsets
     for numeric labels. Errors report the end position. */
  let token = lexbuf =>
    switch (rest^) {
    | [] => Parser.EOF
    | [(token, start, stop), ...tl] =>
      rest := tl;
      lexbuf.lex_start_p = start;
      lexbuf.lex_curr_p = stop;
      token;
    };
  parse(Parser.program, token, Lexing.from_string(""));
};
