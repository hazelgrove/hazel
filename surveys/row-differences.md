# What the printing row does differently from dev, in programs

The row is #2888, #2884, #2894 to #2903, #3577, #3585, #3587, #3605, #3634, #3649.

**What was compared.** dev is `origin/dev` at 74c6167871. The end of the row is `a7d5f42fe4` (#3649
with the last commit of #3605), with that same dev merged in, so newer commits of dev are not
counted as differences. In `src` this merge had no conflict.

**Not the commit this job was given.** 8cc0930766 says that it joins the row, but its files are those
of #2888 and #2884 alone: the last merge names the other sixteen as ancestors and keeps none of their
code (`git diff 5b75b492fa 8cc0930766` is empty). If it were landed, git would
also count the sixteen as merged. It was built
too, as it has the newest repairs of #2888 and #2884, which the end does not have yet. Where they
change an answer, the table says so.

**How.** Every row was tried on both builds with a small program that presses the keys, loads, saves,
copies and prints. Rows marked ● were also seen in the page in headless Chromium, rows marked ▸
in the command line. `⬡` is a hole and `¦` the caret. The pull request in each row comes from the
descriptions. The build of 8cc0930766 only confirms whether a change is in #2888/#2884 or above.

## The differences

### Typing and editing

| Program | What to do | dev | the end of the row | From | Program is |
|---|---|---|---|---|---|
| `if true then 1 else 2` ● | Backspace the `h` of `then`, type it again | the text is whole again, but `then` no longer belongs to the `if`: the result is `if (true then 1) then ⬡ else 2` | the program as before, result `1` | #2888 | valid |
| `fun x -> x` ● | the same with the `-` of `->` | a broken expression | the function as before | #2888 | valid |
| `test true end` | the same with the `n` of `end` | `end` stands alone, with a hole after it | the test as before | #2888 | valid |
| `let x = 1 in x` ● | press Delete on the `t` of `let`, type `t` | broken | **still broken here**; whole with the newest #2888 | #2888 | valid |
| `1 : Int - 2` ● | type it, paste it or load it | three errors, result `⬡` | no error, result `-1` | #2888 | valid |
| `type T = +A(Int) +B in A(1)` | type `T = +A(Int) +B in A(1)`, then `type ` in front | another program than the text says | the program that the text says | #2888 | valid |
| `"s""a"` ● | type it | the second string loses its quote: `"s"a""` | both strings stay, with the missing operator marked | #2903 | broken |

### Results, the stepper, `./hazel run`

| Program | What to do | dev | the end of the row | From | Program is |
|---|---|---|---|---|---|
| `fun x -> x - (-5)` ● | open the function in the result | `x - (- 5)` | `x - (-5)` | #2900 | valid |
| `let n = -5 in fun x -> n(x)` ▸ | run | `-5 (x)`, which means `-(5(x))` | `(-5)(x)` | #2900 | has a type error |
| `fun x : Int -> x` ▸ | `./hazel run` | `fun x:((Int)):(Int) -> x` | `fun x:Int:Int -> x` (the type is still there twice) | #2895 | valid |
| `fun x -> module M = { let y = x } in M.y` ▸ | run | `let M = … in M.y` | `module M = … in M.y` | #2898 | valid |
| `let y` | show it as the stepper does | `let y ⬡ ⬡`; read and shown again `let (y ⬡ ⬡) ⬡ ⬡` | `let y` each time | #2899 | broken |
| `module M : { x : Int } = { let x = 1 } in M.x` | show it as the stepper does | `module M:{ x; Int } = …` | `module M:{ x:Int } = …` | #2894 | valid |

### Formatting (Cmd-Shift-S; tried in the page with Ctrl-Shift-S)

| Program | What to do | dev | the end of the row | From | Program is |
|---|---|---|---|---|---|
| `1 - -5` | format | `1 - - 5` | `1 - -5` | #2900 | valid |
| `[1,`, blank line, `2]` ● | format | the blank line goes: `[1, 2]` | it stays | #3605 | valid |
| `1 + #c# 2` ● | format | `1 #c# + 2` | unchanged | #3605 | valid |
| `case 1`, `\| 1 => 2`, `3` on three lines ● | format | `3` moves up into the case: `\| 1 => 2 ⬡ 3` | `3` stays on its line, outside of the case | #3605 | broken |
| `if true then 2` ● | format | `if true then2`, which is another program when loaded again | unchanged | #3605 | broken |
| `let x = 1`, `2` on two lines ● | format | `let x =1 ⬡ 2` | two lines, as written | #3605 | broken |

### Probes and tables

| Program | What to do | dev | the end of the row | From | Program is |
|---|---|---|---|---|---|
| `2 * ^^probe(1 + 2)` ● | type or paste | the probe takes in the `2 *`; result `4` | code `2 * (1 + 2)`, the probe on the sum; result `6` | #2888 | valid |
| `-^^probe(1 + 2)` | type or paste | result `1` | result `-3` | #2888 | valid |
| `^^probe(1 + 2) + 1` ● | type | the code reads `1 + 2 + 1` | the code reads `(1 + 2) + 1` | #2888 | valid |
| `(name="Alicia", age=42, active=true)` | probe cut to 40 columns | `(name="Alic…", age=42, active=true)`, although all of it needs only 36 | whole | #3587 | valid |
| `^^table([(name="Alicia", t=(ab="x", b=1234)), (name="Bo", t=(ab="y", b=1))])` ● | look at column `t` | `(…=…, b=…)`, in a column that is too wide | `(ab=…, b=…)`, the column just fits | #3587 | valid |
| `fun x -> x + 1` | probe cut to 6 columns | `<function>`, too wide | `<func…` | #3587 | valid |

### Loading, saving, copying

| Program | What to do | dev | the end of the row | From | Program is |
|---|---|---|---|---|---|
| `let f = fun x ->`, 200 lines of `let`, no `in` at the end | load (a paste reads it the same way) | 39 s | 1.0 s | #3585 | broken |
| `let x=-1 in x` ● ▸ | paste it or load it | `-1`; but two errors if typed | two errors every way (**see "Worse"**) | #2884 | valid on dev |
| `string_length("a\"b")` ● | paste it or load it | one string, marked as an invalid token; three pieces if typed | three pieces every way: `\` is an ordinary character | #2888 | broken |
| `(A : +A +B)` | load it | `A`; three errors if typed | three errors every way. `(A : (+A +B))` is right in both | #2888 | valid on dev |
| `{let x = 1 in x}` | load it | no error; two errors if typed | two errors every way | #2884 | valid on dev |

### Types, errors and modules

| Program | What to do | dev | the end of the row | From | Program is |
|---|---|---|---|---|---|
| `1 : (+A(Int) +B)` ● ▸ | caret on the `1`, read the inspector | expected type `((+ A(Int) + B))` | `(+ A(Int) + B)` | #2895 | type error |
| `{ let a = 1 let b = 2 }` ● | type it, the `;` is missing | result `(a = 1)`: `b` is lost | `(a = 1, b = 2)`, the gap still marked | #3577 | broken |
| `{ x : A }` | read the errors | also "Broken expression" on `A` | only that `x` and `A` are not bound | #2902 | broken |
| `module B = { type T = Bool } in (module B = { type T = Int } in 1) : B.T` ● | read the errors | none | the inner module is marked: expected `B.T`, got `Int` | #3649 | type error |

## How often, in counts

| | tried | dev | end |
|---|--:|--:|--:|
| Formatting changes how the program is read: programs of `hazel-programs/` cut off in the middle | 128 | 40 | 0 |
| The same: whole programs | 72 | 0 | 0 |
| Formatting a second time changes the text again: whole programs | 72 | 6 | 0 |
| Shown inline with types, read back and shown again, the text is another one: whole programs | 72 | 70 | 0 |
| Delete one character and type it again, another program comes out: nine small programs | 172 | 30 | 8 (0 with the newest #2888) |
| The second half typed first, then the first half in front, another program comes out: 40 small programs | 428 | 146 | 38 |

Work, as counts of `bench/perf-compare.sh` (block counts; every run gives the same):

| | change against dev |
|---|---|
| inserting a letter in 100 and in 500 definitions: the edit itself | 55 % less |
| deleting one | 63 % less |
| making the term, cold | 17 to 27 % less |
| reading the text, cold | 0 to 13 % less |
| the type checker after an edit | 19 to 22 % less |
| pasting | 5 % more |
| steps of the evaluator, 74 programs | the same for each |

## Worse than on dev

1. **A sign that touches an operator no longer loads or pastes.** `let x=-1 in x`, `1+-1`, `1*-1`,
   `1/-1`, `1--5`, `1<-2`, `x==-1`, `x!=-1`, `[1,-1]`, `(a=-1)`, `true&&!false`, `let x=!true in x` all run on
   dev when loaded or pasted, and are errors now. They were always errors when typed. So both ways
   agree, but on the worse answer, for code that people bring from elsewhere. `x>-1` and `x>=-1` are fine.
   None of the 73 programs in `hazel-programs/` has such a line. This is a question for the maintainer:
   the ways could also agree by letting typing split these.
2. **One such line makes the whole file slow**, as the fast parser gives up on it: 1,000 definitions with one
   `let change=-5 in` load in 2.3 s, on dev in 0.2 s (one run each). In counts, 80 lines: 14.1 million against
   1.0 million.
3. **Cutting a short value costs more.** `[Some(1), None, Some(3), None]` at 12 columns: 122 thousand
   against 17 thousand counts, at 20 columns 365 against 24. `(name="Alicia", age=42, active=true)` at 20:
   150 against 27. 100 records take 16 to 66 % less.
4. **That list also shows less.** At 20 columns dev shows `[Some(1), None, …+2]`, the end
   `[So…(1), …, …(3), …]`. Two whole items would fit, and the description of #3587 says that whole
   items come first.
5. Pasting is 5 % more work in the benchmark, and 11 to 12 % more for 20 and 40 lines of `let`.
6. Two orders of typing got worse: `{` typed last in front of `type t = Int in 1}`, and `!()` typed last in
   front of `*`. The text is right, but loaded again it is another program.

## What stays wrong

- 38 of the 428 programs typed back half first: 24 are a `case` whose front comes last (38 on dev), the
  rest `hint`, a module's `{`, and a string whose first quote comes last.
- `let x = ^^probe(a)in x` without the space gives the name `ain`. A line commented out and in again loses its
  probe. In a file, `-^^probe(1 + 2)` is still `-1 + 2`. All three are as on dev.
- `./hazel run` shows the type of a function's argument twice: `fun x:Int:Int -> x`.
- The body of a module in a result still shows the inner `let`s: `module M = let y = x in (y=y) in M.y`.
- `1 : { ? }` is shown as `1:()` by `./hazel run`, on both.

## Sentences in the descriptions that are not true at the end

- #2888: "`let x=-1 in x` … is `-1` in a file", and `{let x = 1 in x}` has no errors in a file. Both have two errors
  in a file since #2884.
- #2888: "A paste puts a space there". `let x=` typed and `-1 in x` pasted gives `let x=-1 in x`, without one, and two errors.
- #2888: "Delete now leaves the caret next to the word" holds for #2888, and not yet at the end of the row.
- #3585: 100 nested open functions are "as slow as before". Here they took 1.7 s against 9.2 s on dev (one run each).

## The six to show first

1. **`if true then 1 else 2`: Backspace the `h`, type `h`.** The same text, and on dev another program.
   Anybody who corrects a typo meets this.
2. **`2 * ^^probe(1 + 2)`: type it.** On dev looking at a value changes the result from 6 to 4.
3. **`case 1`, `| 1 => 2`, `3` on three lines: format.** On dev formatting moves the `3` into the case; it did so
   in 40 of 128 unfinished programs.
4. **`fun x -> x - (-5)`: open the result.** `(- 5)` becomes `(-5)`, small, but in every result with a negative number in a function.
5. **An unfinished function of 200 lines: load it.** 39 s, now 1 s.
6. **`let x=-1 in x`: paste it.** The one to decide: it ran on dev, and now it does not.

## The ideas of the row

- **The text decides the program.** Which form a token belongs to follows from the text alone, and no longer
  from the order in which it was typed; for finished programs a law checks this on random ones.
- **One step puts things right after every edit.** An edit can take a delimiter from its form or leave a hole
  behind. Every edit now ends in one shared step that repairs this.
- **The editor is the judge, the fast parser only its shortcut.** Where the fast parser would read a text in
  another another way than typing does, it declines, and the editor reads the text. So a file means what typing it would mean.
- **What is printed can be read back.** Results, the stepper and the formatter print parentheses where the
  editor's own precedences need them, and nowhere else. So printing, reading and printing again gives the same text.
- **Unfinished code stays unfinished.** The printer does not close a parenthesis or add a hole that nobody wrote.
  It shows an unfinished form as far as it goes.
- **One function knows where an unfinished form ends.** Hazel already completes unfinished programs in order to run them. The
  formatter and the indentation now ask that function, so they keep the line breaks that matter.
- **Finished pieces are put aside while the rest is read.** A text that has to be typed in was gone over
  again for each character. Now a finished piece waits outside until something needs it.
- **Only the printer knows how wide something is.** Probes and tables had their own count of the width of every form.
  Now they print the value, and leave parts out until it fits.
- **The random programs contain every form.** A law only finds faults in forms that its programs
  contain. All 145 forms of the grammar are drawn now, 136 before (from the description of #3649, not counted again).

## Not tried

macOS keys, Firefox and Safari, dragging a probe wider in the page (the widths come from the test program),
the assistant's edits, exercises and derivations, and the repository's test suites. The times are single runs; the counts are exact.
