Every serializer a file's types may derive is excluded, in both syntaxes. A
file that derives nothing gets no entry.

  $ mkdir src
  $ cat > src/a.re <<'END'
  > [@deriving (sexp, yojson)]
  > type t = int;
  > END
  $ cat > src/b.ml <<'END'
  > type 'a box = 'a list [@@deriving sexp]
  > END
  $ echo 'type u = int;' > src/c.re
  $ ./gen_bisect_exclude.exe src/*
  file "src/a.re" [
    name "__t_of_sexp__";
    name "sexp_of_t";
    name "t_of_sexp";
    name "t_of_yojson";
    name "yojson_of_t";
  ]
  file "src/b.ml" [
    name "__box_of_sexp__";
    name "box_of_sexp";
    name "box_of_yojson";
    name "sexp_of_box";
    name "yojson_of_box";
  ]

Other files are not looked at, so one that has vanished (here a dangling link)
does no harm.

  $ ln -s vanished src/a.cmxs.startup.o
  $ ./gen_bisect_exclude.exe src/* | grep file
  file "src/a.re" [
  file "src/b.ml" [

A handwritten definition keeps its probes, whatever sits between the keyword
and its name. A re-export is not a definition, so it stays excluded. (A binding after [and]
is also read as a possible type name; the extra names match nothing.)

  $ rm src/*
  $ cat > src/a.re <<'END'
  > [@deriving (sexp, yojson)]
  > type /* the type */ t = int;
  > let /* block /* nested */ */ sexp_of_t = x => x;
  > let // line
  >   t_of_sexp = x => x;
  > let /* before rec */ rec /* after rec */ t_of_yojson = x => x
  > and /* after and */ yojson_of_t = x => x;
  > let __t_of_sexp__ = /* re-export */ __t_of_sexp__;
  > END
  $ cat > src/b.ml <<'END'
  > type t = int [@@deriving sexp, yojson]
  > let (* block (* nested *) "*)" *) sexp_of_t x = x
  > let (* before rec *) rec (* after rec *) t_of_sexp x = x
  > and
  >   (* after and *) t_of_yojson x = x
  > END
  $ ./gen_bisect_exclude.exe src/*
  file "src/a.re" [
    name "__t_of_sexp__";
    name "__yojson_of_t_of_sexp__";
    name "sexp_of_yojson_of_t";
    name "yojson_of_t_of_sexp";
    name "yojson_of_t_of_yojson";
    name "yojson_of_yojson_of_t";
  ]
  file "src/b.ml" [
    name "__t_of_sexp__";
    name "__t_of_yojson_of_sexp__";
    name "sexp_of_t_of_yojson";
    name "t_of_yojson_of_sexp";
    name "t_of_yojson_of_yojson";
    name "yojson_of_t";
    name "yojson_of_t_of_yojson";
  ]

Comment markers inside a literal do not start a comment, and a definition
written inside a comment or a string is not one.

  $ rm src/*
  $ cat > src/a.re <<'END'
  > [@deriving sexp]
  > type t = int;
  > let url = "http://x /*";
  > let quote = '"';
  > let raw = {js|" //|js};
  > let sexp_of_t = x => x;
  > /* let t_of_sexp = x => x; */
  > let doc = "let __t_of_sexp__ = 1";
  > END
  $ ./gen_bisect_exclude.exe src/*
  file "src/a.re" [
    name "__t_of_sexp__";
    name "t_of_sexp";
    name "t_of_yojson";
    name "yojson_of_t";
  ]

A stray apostrophe in a block comment cannot run past the end of the
comment. A complete character consumes both apostrophes, even beside a
string that starts with an apostrophe. Only OCaml treats an octal escape as
a character here. In Reason the last three characters form a quoted double
quote instead.

  $ rm src/*
  $ cat > src/a.re <<'END'
  > [@deriving sexp]
  > type t = int;
  > /* it's '\ */
  > let sexp_of_t = x => x;
  > let c = 'c';
  > /* '"' and '\"' and 'a'"'b'" */
  > /* '\o141'"' */
  > let t_of_sexp = x => x;
  > END
  $ cat > src/b.ml <<'END'
  > type t = int [@@deriving sexp]
  > (* it's '\ *)
  > let sexp_of_t x = x
  > let c = 'c'
  > (* '"' and '\"' and 'a'"'b'" *)
  > (* '\o141'"'b'" *)
  > let t_of_sexp x = x
  > END
  $ ./gen_bisect_exclude.exe src/*
  file "src/a.re" [
    name "__t_of_sexp__";
    name "t_of_yojson";
    name "yojson_of_t";
  ]
  file "src/b.ml" [
    name "__t_of_sexp__";
    name "t_of_yojson";
    name "yojson_of_t";
  ]

A quote inside a quoted string or a quoted extension, whatever its delimiter,
hides none of the bindings after it. In the normalized examples the opening
delimiter uses U+00E9 and the closing one uses e followed by U+0301.

  $ rm src/*
  $ cat > src/a.re <<'END'
  > [@deriving sexp]
  > type t = int;
  > let plain = {|a " b|};
  > let sexp_of_t = x => x;
  > let unicode = {é|a " |} b|é};
  > let t_of_sexp = x => x;
  > let normalized = {é2|a " b|é2};
  > let yojson_of_t = x => x;
  > END
  $ cat > src/b.ml <<'END'
  > type t = int [@@deriving sexp]
  > let named = {some_id|a " |} b|some_id}
  > let sexp_of_t x = x
  > let extension = {%foo|a " b|}
  > let t_of_sexp x = x
  > {%%foo.bar délim|a " b|délim}
  > let __t_of_sexp__ x = x
  > let normalized = {é|a " b|é}
  > let yojson_of_t x = x
  > END
  $ ./gen_bisect_exclude.exe src/*
  file "src/a.re" [
    name "__t_of_sexp__";
    name "t_of_yojson";
  ]
  file "src/b.ml" [
    name "t_of_yojson";
  ]

Only a valid quoted opener can carry a string across a comment boundary.
A missing extension name, a stray continuation byte in it, or an uppercase
delimiter leaves the opener as ordinary comment text. A valid Unicode
extension spans the apparent definition of t_of_yojson.

  $ rm src/*
  $ cat > src/a.re <<'END'
  > [@deriving sexp]
  > type t = int;
  > /* {%| */
  > let sexp_of_t = x => x;
  > /* |} */
  > /* {É| */
  > let t_of_sexp = x => x;
  > /* |É} */
  > END
  $ cat > src/b.ml <<'END'
  > type t = int [@@deriving sexp]
  > (* {%| *)
  > let sexp_of_t x = x
  > (* |} *)
  > (* {É| *)
  > let t_of_sexp x = x
  > (* |É} *)
  > (* {%détail.nom| *)
  > let t_of_yojson x = x
  > (* |} *)
  > END
  $ printf '/* {%%foo\200| */\nlet yojson_of_t = x => x;\n/* |} */\n' >> src/a.re
  $ printf '(* {%%foo\200| *)\nlet yojson_of_t x = x\n(* |} *)\n' >> src/b.ml
  $ ./gen_bisect_exclude.exe src/*
  file "src/a.re" [
    name "__t_of_sexp__";
    name "t_of_yojson";
  ]
  file "src/b.ml" [
    name "__t_of_sexp__";
    name "t_of_yojson";
  ]
