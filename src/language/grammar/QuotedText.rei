/* From just past the opening # through a possible closing #. */
let after_hash: Lexing.lexbuf => string;
/* Quoted texts, individual blanks and the intervening runs of code. */
let split: string => list(string);
