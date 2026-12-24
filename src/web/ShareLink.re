open Util;

[@deriving (show({ with_path: false }), eq)]
type t = {
  name: string,
  text: string,
};

let name_param = "name";
let text_param = "share";

let to_params = ({ name, text }: t): list((string, string)) => [
  (name_param, name),
  (text_param, StringUtil.compress(text)),
];

let of_params = (lookup: string => option(string)): option(t) =>
  switch (lookup(text_param)) {
  | None => None
  | Some(encoded) =>
    /* A link cut short in the middle of an escape does not decode. */
    Option.try_with(() => StringUtil.decompress(encoded))
    |> Option.map(~f=text =>
         {
           name: Option.value(lookup(name_param), ~default="Unknown Share"),
           text,
         }
       )
  };

let url = (link: t): string => JsUtil.QueryParams.url_with(to_params(link));

let in_address = (): bool =>
  Option.is_some(JsUtil.QueryParams.get_param(text_param));

let current = (): option(t) => of_params(JsUtil.QueryParams.get_param);

let clear_address = (): unit =>
  JsUtil.QueryParams.remove_params([name_param, text_param]);

let persist_and_clear = (save: unit => unit): unit =>
  if (in_address()) {
    HazelDB.kv_commit(~on_commit=clear_address, save);
  };
