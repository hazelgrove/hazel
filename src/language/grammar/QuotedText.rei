/* From just past the opening # through a possible closing #. */
let after_hash: Lexing.lexbuf => string;
/* One span at a time. A quote with no mate stands alone. Empty at EOF. */
let next: Lexing.lexbuf => string;
/* For loading, a final unmatched quote takes the rest of the input. */
let split: string => list(string);
