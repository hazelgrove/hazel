# `errors-using-tables-midfinal`: evaluator steps on #2254 and dev

Head: d166baa8fa (parameterized-types-4). Dev: e693fda73b (merge base) and
5ec9038b9e (origin/dev), which agree. Counted by `bench/perf_work` as on
`origin/fix/perf-compare-twice`, so with static errors.

## The 71 % did not reproduce

| build | steps | static errors |
|---|---|---|
| dev before #2782 labels (e9bccf969d) | 900 | 1 |
| 28de881456 (base in the PR's performance comment of 18:35) | 900 | not reported |
| dev now (5ec9038b9e), merge base (e693fda73b) | 555 | 1 |
| #2254 before the last labels merges (fbe90f45fb^1, 3f199d0345) | 560 | 1 |
| #2254 head (d166baa8fa) | 560 | 1 |

The head takes 5 steps (0.9 %) more than dev. The PR's performance comment has
900 -> 560 (-37.8 %) for it. I found no pair of builds with +71 %.

## Results and static errors

Both builds report the same single error, "Label not found" at `r.mid`
(line 27), and both `hazel run` print `?`. So dev does not get stuck early here.

## Where the runs part

One transition differs, in the call for `incorrect`: after the lookup of
`gradebook`, the head has `Type ascription | Ascription | Function literal`,
on the argument `fun r -> r.mid`. The call for `correct` has none on either.

## Smallest program

    (fun g : (Int -> Int) -> 1)(fun r -> r.b)

39 steps on dev, 44 on #2254, one static error on both.

## Commit

658932b7bf, "2254: Cast an argument that says less than its parameter" (found
by bisecting e693fda73b..d166baa8fa with the program above). The test is now
`StaticsBase.ascribe_argument`. With its first condition forced to true, the
head takes 555 steps on `midfinal` and 39 on the small program.

## Does the program ask for the work?

Yes, as far as the commit's rule goes. `r.mid` is an error, so the argument's
type is `row -> ?`, which says less than the parameter `row -> Int`, and the
argument is cast. This is deliberate: without it a constructor could hold a
value of any type. Here `scatter_plot` is a hole, so the cast is never used,
and the result is the same.
