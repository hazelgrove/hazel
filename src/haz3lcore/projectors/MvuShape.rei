open Language;

let field: (string, DHExp.t) => DHExp.t;
let strip_wrappers: DHExp.t => DHExp.t;
let of_constructor: DHExp.t => option((string, DHExp.t));
let of_string: DHExp.t => option(string);
let of_bool: DHExp.t => option(bool);
let of_int: DHExp.t => option(int);
let of_list: DHExp.t => option(list(DHExp.t));
let of_tuple: DHExp.t => option(list(DHExp.t));
let of_string_list: DHExp.t => option(list(string));
let of_pair: DHExp.t => option((string, string));
let of_string_bool_pair: DHExp.t => option((string, bool));
let safe_evaluate: DHExp.t => result(DHExp.t, string);
