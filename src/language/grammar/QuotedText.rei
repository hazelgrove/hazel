/* Work counter for lookahead, including failed searches. */
let block_bytes: ref(int);
/* Shared raw pair matches across failed block searches in one lexbuf. */
type pairs;
let pairs: unit => pairs;
/* Text after # and the number of missing closes at its line end. */
let after_hash: (~pairs: pairs=?, Lexing.lexbuf) => (string, int);
/* One span at a time. A quote with no mate stands alone. Empty at EOF. */
let next: (~pairs: pairs=?, Lexing.lexbuf) => string;
/* Even a hash inside a quote can close a comment before a paste. */
let has_hash: string => bool;
/* For loading, a final unmatched quote takes the rest of the input. */
let split: string => list(string);
