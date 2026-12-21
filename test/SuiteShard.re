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

let is_help_option = arg =>
  String.equal(arg, "--help") || String.is_prefix(arg, ~prefix="--help=");

/* Help wins over whatever else is wrong with a command line, but after "--"
   nothing is an option. */
let asks_for_help = argv =>
  List.take_while(argv, ~f=arg => !String.equal(arg, "--"))
  |> List.exists(~f=is_help_option);

/* Everything [list] and [tags] accept besides --help, spelled out in full. */
let list_options = [
  [],
  ...List.concat_map(["auto", "always", "never"], ~f=color =>
       [["--color=" ++ color], ["--color", color]]
     ),
];

let asks_for_a_list = argv =>
  Option.exists(List.nth(argv, 1), ~f=command =>
    List.mem(["list", "tags"], command, ~equal=String.equal)
  )
  && List.mem(
       list_options,
       List.drop(argv, 2),
       ~equal=List.equal(String.equal),
     );

let asks_only_for_information = argv =>
  asks_for_help(argv) || asks_for_a_list(argv);

/* The arguments run_node.sh splits the suite with. */
let split_arguments = [[], ["-q"], ["--quick-tests"]];

let may_run_no_case = (~sharded, argv) =>
  asks_only_for_information(argv)
  || sharded
  && List.mem(
       split_arguments,
       List.drop(argv, 1),
       ~equal=List.equal(String.equal),
     );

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
