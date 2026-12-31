let parse calls s =
  Lexer.reset ();
  let lexer b =
    incr calls;
    Lexer.raw_token b
  in
  Ok (Parser.program lexer (Lexing.from_string s))
