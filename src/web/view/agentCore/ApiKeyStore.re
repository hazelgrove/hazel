open Util;

let key_string = "AGENT_API_KEY";

let save = (key: ApiKey.t): unit =>
  HazelDB.kv_save(key_string, ApiKey.reveal(key));

/* A blank is no key. Saving it also journals a removal that is still
   pending when this tab closes. */
let remove = (): unit => HazelDB.kv_save(key_string, "");

let load = (): ApiKey.slot =>
  Option.bind(HazelDB.kv_get(key_string), ~f=ApiKey.of_input);
