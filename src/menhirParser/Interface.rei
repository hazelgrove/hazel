let parse_program: string => AST.exp;
/* As parse_program, of a text's tokens as Lexer.token gives them, EOF
   included, each with the place where it ends (the buffer's lex_curr_p). */
let parse_lexed_program: list((Parser.token, Lexing.position)) => AST.exp;
