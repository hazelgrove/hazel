let parse_program: string => AST.exp;
type located_token = (Parser.token, Lexing.position, Lexing.position);
/* As parse_program, given every token from Lexer.token including EOF,
   with its start and end positions. */
let parse_lexed_program: list(located_token) => AST.exp;
