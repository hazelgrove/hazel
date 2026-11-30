open Alcotest;
open Language;

let name = (x: option(LivelitName.t)): option(string) =>
  Option.map(x, ~f=LivelitName.to_string);

let tests = (
  "LivelitName",
  [
    test_case("of_string accepts a livelit's name", `Quick, () =>
      check(
        option(string),
        "slider",
        Some("slider"),
        name(LivelitName.of_string("slider")),
      )
    ),
    test_case("of_string rejects a capitalized name", `Quick, () =>
      check(
        option(string),
        "Slider",
        None,
        name(LivelitName.of_string("Slider")),
      )
    ),
    test_case("of_string rejects a name with its caret", `Quick, () =>
      check(
        option(string),
        "^slider",
        None,
        name(LivelitName.of_string("^slider")),
      )
    ),
    test_case("of_token strips the caret", `Quick, () =>
      check(
        option(string),
        "^slider",
        Some("slider"),
        name(LivelitName.of_token("^slider")),
      )
    ),
    test_case("of_token rejects a token without a caret", `Quick, () =>
      check(
        option(string),
        "slider",
        None,
        name(LivelitName.of_token("slider")),
      )
    ),
  ],
);
