/* JSON requests over XMLHttpRequest, plus a server-sent-events stream. */

type method =
  | GET
  | POST
  | PUT
  | DELETE;
module Json: {
  type t = Yojson.Safe.t;
  let t_of_yojson: Yojson.Safe.t => t;
  let yojson_of_t: t => Yojson.Safe.t;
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
/* Calls back once the request completes, with the parsed response body,
   or None when there is none. The HTTP status is not checked. */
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
type streaming_handle = {abort: unit => unit};
/* Calls `on_chunk` for each parsed SSE data line and `on_done` exactly once
   when the response ends, naturally or by `abort`. A network failure or a
   non-2xx status calls `on_error` (status 0 when no response arrived), then
   `on_done`. */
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
