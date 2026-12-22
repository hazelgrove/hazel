/* The user's API key for the assistant's model provider. It must not leave
   the browser it was typed in, except in requests to that provider.

   `t` has no show, sexp or yojson, so a type that derives any of them and
   holds a `t` does not compile. Such a type holds a `slot`, whose text never
   contains the key. */

type t;

/* None if the text can't be a key: it is blank, or has characters that don't
   belong in an HTTP header. The browser's error for those can quote the
   header, key and all, and the crash screen would show it. */
let of_input: string => option(t);

/* The key itself, for the request header, the store that remembers it for
   this browser (ApiKeyStore), and the password field it is edited in. */
let reveal: t => string;

/* Where a model or an action holds the key. Every key is written as the same
   empty value, and whatever is read gives None. */
[@deriving (show, sexp, yojson)]
type slot = option(t);

/* Enough of a key to tell which one is set: its last four characters. Empty
   if none is. Reading a hint shortens it too, so a whole key saved in its
   place does not survive. */
[@deriving (show, sexp, yojson)]
type hint;

let hint_of_text: string => hint;
let hint_of_slot: slot => hint;
let hint_to_string: hint => string;
