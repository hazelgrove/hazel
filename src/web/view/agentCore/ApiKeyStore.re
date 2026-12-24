open Util;

let key_string = "AGENT_API_KEY";

let save = (key: ApiKey.t): unit =>
  HazelDB.kv_save(key_string, ApiKey.reveal(key));

let remove = (): unit => HazelDB.kv_remove(key_string);

let load = (): ApiKey.slot =>
  Option.bind(HazelDB.kv_get(key_string), ~f=ApiKey.of_input);
