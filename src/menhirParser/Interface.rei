let parse_program: string => AST.exp;
/* A caller recording token positions can wrap Lexer.token. */
let parse_program_with_lexer:
  (Lexing.lexbuf => Parser.token, string) => AST.exp;
