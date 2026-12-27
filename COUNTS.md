# #2896 · What the tests say now, and what they saw

For the tour; not part of the pull request's change.

## The properties

Full run at seed 42. "Excused" had the property fail with a known shape.

| Property | Cases | Really compared | Excused | Thrown away |
|---|---:|---|---:|---:|
| `reads_back`: the first print of a program reads back as that program | 1,500 | 1,500, each three times: as read, with parts put in as evaluation does, without its grouping parentheses | 9 | 0 |
| `prints_alike_again`: what the first print of a program reads back as prints as the same text | 1,500 | the same three | 0 | 0 |
| `a_call_is_no_two_pieces`: a call in a hole and its two pieces side by side are two programs with two prints | 1,500 | 363 with a call in a hole (at least 150 are asked for) | 0 | 1,137 have no call |
| `equal_as_their_prints`: two programs are equal exactly when what their prints read back as is the same | 1,000 | 1,000, of them 630 of two different programs (at least 200 are asked for) | 0 | 0 |
| `every_tile_is_green`: if nothing was known of a type before the run, every tile of its print is green | 300 | the rest | 0 | about 3 % (62 of 2,000 drawn apart); 30 % before |

At 7: 352 calls, 12 excused with the same text, 3 with another. At 99: 331 calls, 9 and 0.

## The exceptions left

"Needed" is counted on 24,000 programs drawn apart (seeds 204 to 207, 6,000 each,
two seeds as read and two without grouping parentheses). One program can need two.

| Shape | Text | Needed | Verdict | Reason |
|---|---|---:|---|---|
| `lacks_an_operand` | `1 : Int !!! - 2` | 12 | tolerable | Same text. The missing operand's `?` is read as a type. |
| `has_a_body_in_a_type` | `1 : (Int, let y = 1 in 1)`, `1 : 1x(1 A == fun a -> 1)` | 19 | tolerable | Parentheses in a type are read as a type's. The text can change at the second print. |
| `groups_before_a_piece` | `1 : poly a -> 1 : A 2` | 17 | tolerable | The same; same text. |
| `groups_a_call` | `1 : 2().a(1)` | 8 | to be repaired | The call becomes two pieces. A type needs a form for an empty call. |
| not drawn by the law | `let ! ! ! x = 1 in 1` | – | to be repaired | Prints `! ! (! x)`, then `! ! (!x)`. Dev has it too, and worse. |
| `says_nothing` (colors of types) | `?`, `(abs t -> ?)(Int)` | 62 of 2,000 | justified | Runtime learned nothing there. |
| "Round-Trip: Fuzz" at seed 7 | `if?]t?` | 1 seed | to be repaired | Gains a space and a `?`. Listed in the test; the reader saw it fail before this round. |

Gone: up to five rounds of printing before anything is compared; `((x))` taken for
`(x)`; `M(())` taken for `M()`; two pieces never tried after another; names,
projections and extensions left out of the colors.

## The planted mistakes

One at a time: the quick tests of printing and reading at 42, and 8,000 random programs.
m and r are the reader's numbers, n mistakes in this round's repairs.

| Mistake | Noticed by | Not noticed by |
|---|---|---|
| m03 last piece ignored on the right | `(1 let x = 1 in 1), 2` | random programs |
| m08 a hole ends in a type only if its last piece is one | `fun (y + x : A) y -> 1` | random programs |
| m09 only the first two pieces are looked at for types | `1 ⧖(1 + x : A) ⧖y` | random programs |
| m11 a tuple's end taken from its first entry | – | anything: the line was not needed and is gone |
| r12 a `;` in a last piece ends no item | ExpToSegment 18 | random programs |
| r17 a lone piece in a hole is given no parentheses | ``fun (`a`=1) + [1] -> 1`` | random programs |
| r18 a call is closed on its right | `fun x : 1().a -> 1` | random programs |
| n01 no space between prefix operators | four examples, 32 random programs | – |
| n02 a type with a piece of another sort gets the usual parentheses | nine examples, some 240 random programs | – |
| n03 an operator between an expression and a type is dropped | `1 : Int !!! 1x %% A`, Edit-Derived 16 and 17, 2 random programs | – |
| n04 an operator has its hole's sort | two examples, 3 random programs | – |
| n05 a type binder loses its brackets | two examples, 14 random programs | – |
| n06 a bare binder after `:` leaves nothing open | `(1 : poly a -> 1()) + 2` | random programs |
| n07 the binder of `abs` is not looked at | operator hole operands 18 | random programs |
| n08 a pattern never starts in a type | `let x : Int -> 1() = 1 in 1`, 1 random program | – |
| n10 the operand of a leading `+` gets parentheses | `fun x : + a : Int -> 1` | random programs |
| n13 the start of a keyword ends a type | `(1 : a) el - 2` | random programs |
| n14 a lone piece gets a second pair | ``fun (`a`=1) + [1] -> 1`` | random programs |

Three more lines of this round that nothing noticed were not needed and are gone.
The reader's other 25 plants were not run again.

## What the properties found here, two programs

* `let - - x = 1 in 1` printed `let --x = 1 in 1`, another operator. Now `let - -x = 1 in 1`.
* `1 : Int !!! 1x %% A` lost its `%%`. Now it stays.

## What is not tested

* By the random programs: module items in braces, signatures, a `!` before a pattern,
  projectors, probes, derivations, Delete.
* The marks of unfinished delimiters are taken off before the comparison.
* Nothing is put into a malformed type as evaluation would.
* Parentheses round one token, and those in a type or a binder, are never taken away.
