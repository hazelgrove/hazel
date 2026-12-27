# Counts for #2897, after the round of repairs

Branch `finish/tests-round-2897`, full run at seed 42 unless said. "Reader" marks a result of the reader's report at 6457ca77b7 that was not run again.

## What the laws say

Both laws ask the same promises of a print for editing (`Promise` in `test/Test_RoundtripFuzz.re`). Each program is printed twice: as it is, and with the parentheses that group taken off, which the printer must then put back.

1. The print has the words of the program, in their order.
2. A parenthesis that is open stays open, and no other one is opened or closed.
3. The printed pieces are the program.
4. The printed text, typed again, is the program.
5. A second print changes nothing.
6. An exact print is the text itself, with its pieces.

A finished program is printed on one line and on several, an unfinished one on one line only.

| Law | Cases | Really compared | Excused in part | Thrown away |
|---|---:|---:|---|---:|
| a finished program keeps its words and its meaning when printed | 150 | 150 | 4 prints before a label's `=`, 2 exact prints for a sum's space | 0 |
| an unfinished program keeps its words and its meaning when printed | 438 (290 with something unfinished) | 400 | 2 prints before a label's `=`, 3 exact prints for a sum's space | 38 |

"Excused in part" counts prints, not programs: a program has up to four, and its other promises are still asked. In the quick tests the laws run 4 and 5 programs.

## The exceptions that are left

Every one has a test "known to fail: …" with the text. It turns red once the fault is gone.

| Exception | Text | Count at 42, 7, 99 | Verdict | Reason |
|---|---|---|---|---|
| a `(` after a missing operator, text only | `x x.a -> x.a` | 0, 0, 6 prints | justified | a missing operator has no spelling but a space |
| parentheses that the print adds before a label's `=` | `x == y !: fun z -> z : A = 1` | 6, 3, 4 prints | to be repaired, dev too | malformed before and after. The printer would have to know what follows |
| the space in a sum's entry, exact print only | `1 : (+ A (Int))` | 5, 3, 5 exact prints | tolerable | the term does not keep the space |
| left out: a bracket open in a pattern or a binder | `let ( x = ( x.a , b`, `f @< rec (t -> poly t -> a >` | 34, 35, 36 programs | to be repaired, dev too | completion lets the open bracket take the rest |
| left out: a comma after a definition without its `in` | `let x = 1 x , 2` | 4, 1, 3 programs | to be repaired, dev too | the body gets parentheses that read as a call |
| left out: a signature that completion takes out of its type | `type t = ? { let x : a }` | 0, 1, 0 programs | to be repaired, dev too | completion has to keep it in the type |

Not excused, as the laws hardly draw them, but named as known to fail: two items side by side, `{ let x = 1 y }` and `{ type u = a |> rec u -> a }`, are printed with a `;` between them. Dev does the same, and another test asks for it.

Gone: the exception for signatures, the excuse for stray pieces, the assumption that no operand or delimiter is missing, and `PrintedHoles`.

## Planted mistakes

"Laws" are the two random laws, two seeds of 500 programs each. "Fixed" are the fixed examples.

| Mistake | Noticed by | Not noticed by |
|---|---|---|
| P15 unfinished delimiters are closed | law of unfinished programs (over 200 of 500), fixed (reader) | law of finished programs |
| P01 only one operator of `x, y, z` printed | both laws, fixed (reader) | |
| P03 the user's own parentheses dropped | law of unfinished programs, fixed (reader) | law of finished programs |
| P09 the `;`s of a signature in the wrong order | law of unfinished programs, fixed (reader) | law of finished programs |
| P14 a hole's operator always at its host's sort | both laws, fixed (reader) | |
| R01 crossed parentheses stay | law of unfinished programs at one of two seeds, fixed (reader) | law of finished programs |
| R02 unfinished text not remolded | law of unfinished programs, fixed (reader) | law of finished programs |
| R07 a type item without parentheses | both laws, fixed | |
| R13 signature items split | both laws, fixed (reader) | |
| no grout in unfinished text | law of unfinished programs | law of finished programs |
| `rec` before an open parenthesis lost | law of unfinished programs | law of finished programs |
| a number does not end a type | both laws | |
| a type before a missing `in` or `>` without parentheses | fixed; the law found the fault itself | |
| P02 crossed parentheses dropped at the top only | fixed (reader) | both laws |
| P05 terms to the right of an arrow forgotten | fixed (reader) | both laws |
| R05 left operand of a type | fixed (reader) | both laws |
| P11 a binder's body never in parentheses | fixed, new: `1 : (rec t -> A + Int)` | laws not tried |
| P12 a missing first delimiter not seen | fixed, new: `1 : a > x ) , 2` | laws not tried |
| P06, P07, P13, R09, R12, R16 | the code is gone, as no program needed it | |
| P04, P08, P10, R03, R08, R11, R18 | an earlier random law and fixed (reader) | not run again |
| R04, R06, R10, R14, R15, R17 | fixed (reader) | not run again |

## What the properties found here

* `{ type t = (poly t -> a ; b) ; x }` with the parentheses taken off: they did not come back, so `b` became an item of its own. Found at seed 99.
* `if 2 then type u = a ; x`: the first form of the grout repair changed its pieces. Shrunk from a generated unfinished program.

The same laws also led to `( type t = ( a : a ) ; x` and `f @< ( a > b ) >`, where the type lost needed parentheses. All four are right now and have fixed examples.

## What is not tested

* Projectors, probes, comments, line breaks, strings and derivations in the generated programs.
* An unfinished program printed on several lines. Its line breaks say where a missing delimiter goes, so another layout is another program.
* Menhir as a second judge of the text.
* Prints of elaborated and evaluated programs, beyond the fixed examples.
* The edit fuzz at seed 7 fails (`?>if?]t?` gains a space). It fails on the base too and is listed in the file.
