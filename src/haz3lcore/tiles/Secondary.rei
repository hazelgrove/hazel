[@deriving (show({with_path: false}), sexp, yojson, eq)]
type t = Language.Secondary.t;
let mk_space: Util.Id.t => Language.Secondary.t;
let mk_newline: Util.Id.t => Language.Secondary.t;
let construct_comment: string => Language.Secondary.secondary_content;
let mk: (Util.Id.t, string) => t;
let is_space: t => bool;
let is_linebreak: t => bool;
let is_comment: t => bool;
let get_string: Language.Secondary.secondary_content => string;
let length: t => int;
let columns: t => int;
let id: Language.Secondary.t => Util.Id.t;
