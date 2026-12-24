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

let has_crashed = ref(false);

let clear_address = (): unit => {
  has_crashed := false;
  JsUtil.QueryParams.remove_params([name_param, text_param]);
};

let may_save_on_leave = (~crashed: bool): bool => !crashed && !in_address();

let clear_unreadable = (): unit =>
  if (in_address() && Option.is_none(current())) {
    clear_address();
  };

let save_now = (~crashed: bool, ~save: unit => unit): unit => {
  has_crashed := has_crashed^ || crashed && in_address();
  if (! has_crashed^ && in_address()) {
    save();
    clear_address();
  };
};

let before_leaving_slide = save_now;

let after_change =
    (~crashed: bool, ~changed: unit => bool, ~save: unit => unit): unit => {
  has_crashed := has_crashed^ || crashed && in_address();
  if (! has_crashed^ && in_address() && changed()) {
    save_now(~crashed, ~save);
  };
};

let after_save = (~crashed: bool): unit =>
  if (!crashed && in_address()) {
    clear_address();
  };
