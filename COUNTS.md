# Counts of #2903

"At 42" is a full run with `QCHECK_SEED=42`. ⏎ is a line break.

**What is promised.** Whatever is typed, Hazel can print it and read the print,
and nothing typed is lost. If no delimiter is missing, the print also reads as
the same program and does not change any more.

*Finished* below means that no delimiter is missing. *Mistyped programs* are
drawn programs with a few tokens changed, left out or put in.

## Properties, at 42

| Property | cases | really compared | excused | thrown away |
|---|---|---|---|---|
| Every print can be read | 200 | 200 | 0 | 0 |
| The print has every character that was typed, in order, and no others | 200 | 200 | 0 | 0 |
| The print of a finished program reads as the same program | 112 | 110 | 2 | 0 |
| The print of a finished program prints as itself | 112 | 112 | 0 | 0 |
| From the second print on nothing changes, finished program | 112 | 112 | 0 | 0 |
| The same, unfinished program (counted: 196 of all 200 must hold) | 88 | 88, all held | 0 | 0 |
| An unfinished program printed over several lines reads as the same program (counted: 190 of all 200, finished included, must hold) | 88 | 88, all held | 0 | 0 |
| A quote typed after a closed string, label or comment opens a new one (all pairs and triples of `"s"`, `""`, `` `a` ``, `#c#`; same without a seed) | 80 | 80 | 0 | 0 |

At 7 and 99 too all hold, except that of the 200 programs 199 and 199 hold still
from the second print on, and 197 and 199 are finished or read as the same
program over several lines.

The quick run draws 2 mistyped programs instead of 200, and all 80 quoted ones.

"Every character" leaves out what the printer sets itself: spaces, line breaks,
parentheses, the marks of holes (`?`, `¿`, `⧖`), `;`, the backquotes of labels,
and the comment `#c#`, which a print does not hold. So a lost parenthesis is
noticed only if the program then reads differently.

## Exceptions left

| Exception | Example | at 42 | Verdict | Why |
|---|---|---|---|---|
| A hole's later piece opens with `(`: neither the same program nor the same print is asked | `w (1, 2)` as two pieces of a hole | 0 | tolerable, #2856 | no text reads back as that hole; the second print holds still |
| A type or a labeled entry split out of an item: the same program is not asked | `{ let x = 9 : w SInt }` | 2 | tolerable | `SInt` comes back as an expression; the text is kept and holds still |
| A string over two lines: nothing is asked | `"a⏎b"` | 0 | to be repaired in #2888 | its lexer refuses the line break; take `has_string_over_lines` out then |
| Unfinished program: the one-line print need not read as the same program | `x (⏎+ 1` | 88 | justified | the line breaks decide where it ends; the print over several lines is compared instead |

Removed: the keyword left in a hole (needed by 0 of 309 finished cases), the
unclosed parenthesis before a line break, the second reprint, and the excuse of
unfinished programs from every check.

Known to fail, each named in the test `Known to fail on unfinished programs`:

| Program | What fails |
|---|---|
| `1 : { p let⏎module⏎N }` | every print ends one more declaration with `;` |
| `case⏎^b:Float⏎  let⏎  \|` | one space changes after the second print |
| `(x +⏎x@<Int> == x` | over several lines, `(` becomes an argument |
| `{ 7 type ? x;⏎x; 1 }` | over several lines, `type` takes the next line |

In other draws, about 2 in 1,000 unfinished programs still change at the third
print, and about 2 in 100 read as another program over several lines. So the two
counted properties have a limit and are not asked of every case.

## Planted mistakes

One at a time, at 42. "Random law" is the 200 mistyped programs; "quoted" the 80
quoted ones.

| Mistake | Noticed by | Not noticed by |
|---|---|---|
| This PR's repair taken out | quoted, random law | |
| Only strings open anew, not labels and comments | quoted | random law |
| `"` before a string no longer steps over it | quoted, random law | |
| A comment no longer counts as closed | quoted, random law | |
| Forms of another sort lose their delimiters | example, random law | |
| The line break that ends an unfinished form is dropped | 2 examples | random law |
| An implied hole is printed | example | random law |
| A type binder's parentheses are added again | example | random law |
| A module drops a token it can't read | random law | quick run |
| No parentheses for a hole's operands | 2 slow examples here, 13 quick tests of the printer | random law (also at 1) |
| An unknown operator splits a signature | 1 slow example | quick run, random law (also at 1) |

The reader's two others (a label's closing quote; the caret after a closing
quote) were noticed by the random law in their runs. I did not repeat them.

## What the properties found here

- `{ 5; let a = 1 ) }` printed as `{ 5; a  1) }`. dev keeps the `let`, so this
  was a regression. Now `{ 5; let a = 1) }`.
- `theorem x y _; _` printed one more `?` each time. Now it holds still.

## Fails already in the base

The full test "Menhir through ExpToSegment and back, more" fails at 42, 7 and 99,
in the base (`18c81ee709`) with the same programs: a `type` or `module` right
after a dot, ``(_ .type ^_^ = Void in `x`, _)``. Not traced, not repaired here, and
not tried on dev.

## Not tested

Half-typed words, Backspace and Delete, selections, typing in the middle of a
program, projectors, comments other than `#c#`, and a string over two lines. All
text is typed from left to right.

## The description

"Printing mistyped code a third time leaves it unchanged" is not true of all
unfinished code. Right would be: "Printing mistyped code keeps what was typed.
If no delimiter is missing, the second print is the last change, and usually the
first is. With a delimiter missing, a few programs still change, such as
`1 : { p let⏎module⏎N }`, where each print adds a `;`."
