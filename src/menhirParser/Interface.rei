let column_num: Lexing.position => int;
let string_of_pos: Lexing.position => string;
let parse:
  ((Lexing.lexbuf => Parser.token, Lexing.lexbuf) => 'a, string) => 'a;
let parse_program: string => AST.exp;
