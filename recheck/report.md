# Six old pull requests, rechecked 2026-12-24

States: dev 28de881456; finish/3369 83996c6894; base (#2782) 540148f05c;
parameterized-types-4 (#2254) fbe90f45fb; #2887 2cf76fa2d5 (already in dev,
merged as 69f7e9bbc2); #3036 8f5d71b3f0 (open).

| PR | Program | What it gives there | Still needed |
|----|---------|---------------------|--------------|
| #3107 | `let y : ? = 9 in let r : Int = y in r`, Int edited to Bool | finish/3369: seeded equals cold (dev: stale) | nothing, once #3369 is in |
| #3075 | `float_mod(7., 3.)` | dev: `1.0` | nothing |
| #3072 | `let x = f y in⏎x` through `format` | dev and #2887: note on stderr, one line | nothing |
| #3083 | complete at `let $h¦ = 1 in ?` | dev: offers `ole` | all |
| #3078 | `(7, 0) \|> int_mod` | base and #3036: hole shows `int_mod(7, 0)` | all; write it on top of #3036 |
| #3189 | `select_labels((a=1, b=2), 1)` | base and #2254: the `1` is no longer `Int` when checked again (but `?` vs `(?)`) | nothing |

Sentences for closing:
- #3107: "#3369 fixes this: #3107's programs, and new ones, give the same result seeded and cold on finish/3369 (83996c6894)." Close only when #3369 has merged.
- #3075: "dev already uses the exact fmod for float_mod (cf86965287), and it agrees bit for bit with Float.rem on 200,000 random pairs, less any zero divisors."
- #3072: "#2887 put the same fix into dev: the note goes to stderr on one line, keeps non-ASCII text readable and is cut between characters."
- #3189: "#2782 already stops a non-label argument from being typed as itself when checked again, and a bare `_` now agrees."

Patches and outputs in this directory apply to the states they name. Each
patch holds test changes only.
