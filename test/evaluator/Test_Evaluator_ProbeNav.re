open Alcotest;
open Language;

/* Where the up and down arrows stop (Shown.line.is_reachable), on call stacks
 * made by hand. */

let frame = (fn_def_id: Id.t): CallStack.frame => {
  id: Id.mk(),
  name: None,
  fn_def_id: Some(fn_def_id),
};

let mk_sample = (~frame=None, line: Id.t, call_stack: CallStack.t): Sample.t => {
  id: 0,
  syntax_id: line,
  value: IdTagged.FreshGrammar.Exp.empty_hole(),
  env: Sample.Env.empty,
  call_stack,
  args: None,
  frame,
  time: {
    f: 0.0,
  },
  seq: 0,
  origin: Probe,
  step_start: 0,
  step_end: 0,
};

let foo = Id.mk();
let double = Id.mk();
let in_foo = frame(foo);
let in_double = frame(double);
/* a recursive call of foo */
let again = frame(foo);

/* Whether a line with a sample in the call `target` is reachable from `here`,
 * where another line has one. */
let reaches = (~pinned=?, ~frame=None, ~here, target) => {
  let line = Id.mk();
  let shown =
    Shown.of_run(
      {
        calls: CallStack.ids_of_stack(here),
        index: List.length(here) - 1,
        probe: None,
        pinned: Option.map(pinned, ~f=CallStack.ids_of_stack),
      },
      Id.Map.of_alist_exn([
        (line, [mk_sample(~frame, line, target)]),
        {
          let other = Id.mk();
          (other, [mk_sample(other, here)]);
        },
      ]),
    );
  Option.value_exn(Shown.line(line, shown)).is_reachable;
};

let case = (name, expected, actual) =>
  test_case(name, `Quick, () => check(bool, name, expected, actual()));

let tests = (
  "ProbeNav.ReachabilityRule",
  [
    case("under a pin: the same call", true, () =>
      reaches(~pinned=[in_foo], ~here=[in_foo], [in_foo])
    ),
    case("the same function, called elsewhere", false, () =>
      reaches(~pinned=[in_foo], ~here=[in_foo], [in_foo, in_double])
    ),
    case("up to the caller, another function", true, () =>
      reaches(
        ~pinned=[in_double, in_foo],
        ~here=[in_double, in_foo],
        /* the line of the pinned call: the others are hidden there */
        ~frame=Some(in_double),
        [in_foo],
      )
    ),
    case("down to a callee, another function", true, () =>
      reaches(~pinned=[in_foo], ~here=[in_foo], [in_double, in_foo])
    ),
    case("not to a deeper call of a recursion", false, () =>
      reaches(
        ~pinned=[in_foo],
        ~here=[again, in_foo],
        [again, again, in_foo],
      )
    ),
    case("nor to a shallower one", false, () =>
      reaches(
        ~pinned=[in_foo],
        ~here=[again, again, in_foo],
        [again, in_foo],
      )
    ),
    case("without a pin, to both", true, () =>
      reaches(~here=[again, in_foo], [again, again, in_foo])
      && reaches(~here=[again, again, in_foo], [again, in_foo])
    ),
    case("but not beside where you are", false, () =>
      reaches(~here=[in_foo], [in_double])
    ),
    case("from the top level, everywhere", true, () =>
      reaches(~here=[], []) && reaches(~here=[], [in_double, in_foo])
    ),
  ],
);
