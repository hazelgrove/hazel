/* `is_potential_token` is whether the editor has a string as one token when it
   is typed (Haz3lcore.Form decides that): the parser fails where the editor
   would read two of its tokens as one. */
let parse_program: (~is_potential_token: string => bool, string) => AST.exp;
type located_token = (Parser.token, Lexing.position, Lexing.position);
/* As parse_program, given every token from Lexer.token including EOF,
   with its start and end positions. */
let parse_lexed_program: list(located_token) => AST.exp;
