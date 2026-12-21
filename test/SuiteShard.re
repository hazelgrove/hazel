open Core;

type t = {
  index: int,
  count: int,
};

let parse = (s: string): option(t) =>
  Option.(
    String.lsplit2(s, ~on='/')
    >>= (
      ((index, count)) =>
        both(Int.of_string_opt(index), Int.of_string_opt(count))
    )
    >>= (
      ((index, count)) =>
        some_if(
          0 <= index && index < count,
          {
            index,
            count,
          },
        )
    )
  );

let of_env =
  fun
  | None
  | Some("") => Ok(None)
  | Some(s) =>
    switch (parse(s)) {
    | None =>
      Error(
        Printf.sprintf(
          "HAZEL_TEST_SHARD must be i/N with 0 <= i < N, not %S",
          s,
        ),
      )
    | Some(shard) => Ok(Option.some_if(shard.count > 1, shard))
    };

let select = ({ index, count }, suites) => {
  let (_total, kept) =
    List.fold_map(
      suites,
      ~init=0,
      ~f=(offset, (title, cases)) => {
        let mine =
          List.filter_mapi(cases, ~f=(i, case) =>
            Option.some_if((offset + i) % count == index, (i, case))
          );
        (offset + List.length(cases), (title, mine));
      },
    );
  List.filter(kept, ~f=((_, cases)) => !List.is_empty(cases));
};

/* Alcotest reads the title as a Perl regex. (Not String.concat_map, which
   raises a TypeError under js_of_ocaml.) */
let quote_regex = title =>
  String.to_list(title)
  |> List.map(~f=c =>
       String.mem("\\^$.|?*+()[]{}", c)
         ? "\\" ++ String.of_char(c) : String.of_char(c)
     )
  |> String.concat;

let asks_only_for_information = argv =>
  switch (argv) {
  | [_, "list" | "tags", ..._] => true
  | _ =>
    List.exists(argv, ~f=arg =>
      String.equal(arg, "--help") || String.is_prefix(arg, ~prefix="--help=")
    )
  };

/* What QCheck reads to decide which cases it draws, and how many. */
let qcheck_variables = [
  "QCHECK_SEED",
  "QCHECK_LONG",
  "QCHECK_LONG_FACTOR",
  "QCHECK_COUNT",
];

let rerun_command = (~getenv, ~title, ~index) => {
  let env =
    List.filter_map(qcheck_variables, ~f=name =>
      Option.map(getenv(name), ~f=value =>
        name ++ "=" ++ Filename.quote(value) ++ " "
      )
    )
    |> String.concat;
  Printf.sprintf(
    "%s./run_tests test %s %d",
    env,
    Filename.quote("^" ++ quote_regex(title) ++ "$"),
    index,
  );
};
