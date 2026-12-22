open Util;

let key_string = "AGENT_API_KEY";

let save = (key: ApiKey.t): unit =>
  HazelDB.kv_save(key_string, ApiKey.reveal(key));

let load = (): ApiKey.slot =>
  Option.bind(HazelDB.kv_get(key_string), ~f=ApiKey.of_input);
