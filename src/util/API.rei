type request = Js_of_ocaml.Js.t(Js_of_ocaml.XmlHttpRequest.xmlHttpRequest);
type method =
  | GET
  | POST
  | PUT
  | DELETE;
let string_of_method: method => string;
module Json: {
  type t = Yojson.Safe.t;
  let t_of_yojson: 'a => 'a;
  let yojson_of_t: 'a => 'a;
  let t_of_sexp: Sexplib.Sexp.t => Yojson.Safe.t;
  let sexp_of_t: Yojson.Safe.t => Sexplib.Sexp.t;
  let pp: (Format.formatter, Yojson.Safe.t) => unit;
  let to_string:
    (
      ~buf: Stdlib.Buffer.t=?,
      ~len: int=?,
      ~suf: string=?,
      ~std: bool=?,
      Yojson.Safe.t
    ) =>
    string;
  let from_string:
    (~buf: Stdlib.Buffer.t=?, ~fname: string=?, ~lnum: int=?, string) =>
    Yojson.Safe.t;
  let int: t => option(int);
  let str: t => option(string);
  let list: t => option(list(t));
  let get_kvs: t => option(list((string, t)));
  let dot: (string, t) => option(t);
  module Parsers: {
    let int_field: (t, string) => option(int);
    let get_json: (t, string) => t;
    let get_string: (t, string) => string;
    let get_json_list: (t, string) => list(Yojson.Safe.t);
    let get_string_list: (t, string) => list(string);
  };
};
let receive: (~debug: bool=?, request) => option(Json.t);
let request:
  (
    ~debug: bool=?,
    ~with_credentials: bool=?,
    ~method: method,
    ~url: string,
    ~headers: list((string, string))=?,
    ~body: Json.t=?,
    option(Json.t) => unit
  ) =>
  unit;
let parse_sse_line: string => option(Json.t);
type streaming_handle = {abort: unit => unit};
let split_sse_lines: string => (list(string), string);
let request_streaming:
  (
    ~with_credentials: bool=?,
    ~method: method,
    ~url: string,
    ~headers: list((string, string))=?,
    ~body: Json.t=?,
    ~on_chunk: Json.t => unit,
    ~on_error: (~status: int, ~body: string) => unit,
    ~on_done: unit => unit,
    unit
  ) =>
  streaming_handle;
