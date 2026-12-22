/* Saved text without the API keys that earlier versions of Hazel wrote into
   it: into the settings, into the log (setting the key was a logged action,
   and importing a file logs that file), and into chats (/key showed the whole
   key). Nothing writes a key there any more (see ApiKey), so this is only
   for text from before that. It is applied where those are read, and to
   nothing else: it goes by shape, and a user's own text can have the same
   one. */

/* None if the text may hold a key but can't be parsed to take it out. */
let clean: string => option(string);

/* An exported file being imported, which may come from an earlier version. */
module File: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t;
  let of_string: string => t;
  let to_string: t => string;
};
