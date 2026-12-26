open Alcotest;
open Util;
module Js = Js_of_ocaml.Js;

/* JsUtil.QueryParams on a page with a given address. */

/* The address after [f], and what [f] gave. */
let at = (href: string, f: unit => 'a): (string, 'a) => {
  let href = ref(href);
  let location = Js.Unsafe.obj([||]);
  let show = () => Js.Unsafe.set(location, "href", Js.string(href^));
  show();
  let push = (_, _, new_href) => {
    href := Js.to_string(new_href);
    show();
  };
  let history =
    Js.Unsafe.obj([|
      ("pushState", Js.Unsafe.inject(Js.wrap_callback(push))),
    |]);
  let result =
    FakePage.with_props(
      FakePage.window,
      [("location", location), ("history", history)],
      f,
    );
  (href^, result);
};
let after = (href, name, value) =>
  fst(at(href, () => JsUtil.QueryParams.set_param(name, value)));

let page = "http://localhost:8000/build/index.html";

let addresses =
  test_case("What setting a parameter makes of an address", `Quick, () =>
    List.iter(
      [
        /* a flag, before and after the parameter */
        ("?wasm", "name", Some("A"), "?wasm=&name=A"),
        ("?name=A&wasm", "name", Some("B"), "?name=B&wasm="),
        ("?wasm&name=A", "name", None, "?wasm="),
        ("?wasm", "wasm", None, ""),
        /* an empty value */
        ("?a=&name=A", "name", Some(""), "?a=&name="),
        /* repeated names: all of the one that is set, none of another */
        ("?a=1&name=A&a=2&name=B", "name", Some("C"), "?a=1&name=C&a=2"),
        ("?a=1&name=A&a=2&name=B", "name", None, "?a=1&a=2"),
        /* a name inside another, or as a value */
        ("?rename=1&b=name", "name", None, "?rename=1&b=name"),
        /* what separates parameters, in a value */
        (
          "",
          "name",
          Some("a&b=c d+é#%"),
          "?name=a%26b%3Dc+d%2B%C3%A9%23%25",
        ),
        /* the fragment stays behind them */
        ("#debug", "name", Some("A"), "?name=A#debug"),
        ("?wasm#debug", "name", Some("A"), "?wasm=&name=A#debug"),
      ],
      ~f=((query, name, value, expected)) =>
      check(
        string,
        query,
        page ++ expected,
        after(page ++ query, name, value),
      )
    )
  );

let reading =
  test_case(
    "What is read of an address",
    `Quick,
    () => {
      let read = (query, f) => snd(at(page ++ query, f));
      let get = (query, name, expected) =>
        check(
          option(string),
          query,
          expected,
          read(query, () => JsUtil.QueryParams.get_param(name)),
        );
      get("?wasm", "wasm", Some(""));
      get("?name=wasm", "wasm", None);
      get("?wasm=0", "wasm", Some("0"));
      get("?name=A&name=B", "name", Some("A"));
      get("?name=a%20b+c%2B%C3%A9", "name", Some("a b c+é"));
      /* a `%` that starts no byte */
      get("?name=100%", "name", Some("100%"));
      let fragment = (query, expected) =>
        check(
          option(string),
          query,
          Some(expected),
          read(query, JsUtil.Fragment.get_current),
        );
      fragment("?wasm#debug", "debug");
      fragment("#", "");
      fragment("?wasm", "");
    },
  );

/* Names and values, a flag having no value. Few names, so that they repeat. */
let param = {
  let name = QCheck.Gen.oneof_list(["wasm", "name", "share", "a b", "é&="]);
  let value =
    QCheck.Gen.(
      oneof([
        return(""),
        oneof_list(["wasm", "a=b&c", "+ +", "100%", "👍🏽"]),
        string_size(~gen=char_range(' ', '~'), 1 -- 5),
      ])
    );
  QCheck.Gen.(pair(name, option(value)));
};
let encode = s => Js.to_string(Js.encodeURIComponent(Js.string(s)));
let decode = s =>
  String.tr(s, ~target='+', ~replacement=' ')
  |> Js.string
  |> Js.decodeURIComponent
  |> Js.to_string;
let query_of = params =>
  params
  |> List.map(~f=((name, value)) =>
       encode(name)
       ++ Option.value_map(value, ~default="", ~f=v => "=" ++ encode(v))
     )
  |> String.concat(~sep="&");
/* A flag and an empty value read alike. */
let params_of = query =>
  String.split(query, ~on='&')
  |> List.filter(~f=s => !String.is_empty(s))
  |> List.map(~f=s =>
       switch (String.lsplit2(s, ~on='=')) {
       | Some((name, value)) => (decode(name), decode(value))
       | None => (decode(s), "")
       }
     );

let only_that_one =
  QCheck_alcotest.to_alcotest(
    QCheck.Test.make(
      ~name="Setting a parameter leaves the others, in their order",
      ~count=300,
      QCheck.make(
        ~print=
          ((params, (name, value))) =>
            Printf.sprintf(
              "?%s with %s",
              query_of(params),
              query_of([(name, value)]),
            ),
        QCheck.Gen.(pair(list_size(0 -- 5, param), param)),
      ),
      ((params, (name, value))) => {
        let before = page ++ "?" ++ query_of(params);
        let href = after(before, name, value);
        let query =
          Option.value(String.chop_prefix(href, ~prefix=page), ~default=href)
          |> String.chop_prefix_if_exists(~prefix="?");
        let others = List.filter(~f=((n, _)) => !String.equal(n, name));
        let (_, read) = at(href, () => JsUtil.QueryParams.get_param(name));
        let same =
          List.equal(((a, x), (b, y)) =>
            String.equal(a, b) && String.equal(x, y)
          );
        same(
          others(params_of(query)),
          others(params_of(query_of(params))),
        )
        && List.count(params_of(query), ~f=((n, _)) =>
             String.equal(n, name)
           )
        == (Option.is_some(value) ? 1 : 0)
        && Option.equal(String.equal, read, value)
        || QCheck.Test.fail_reportf("gives %s", href);
      },
    ),
  );

let tests = ("QueryParams", [addresses, reading, only_that_one]);
