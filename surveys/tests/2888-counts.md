# What the laws of #2888 compare, at seed 42 in full

"Before" is commit `4ad29b1ba1`. "Excused" means that the program was compared, except for the group of
tokens that a named exception covers. The rest of its text, forms, sorts and holes must agree, and the code
must be settled.

After the repairs of `finish/2888-src` these are gone: a symbol lost in a type, the definitions that keep the
form they had when the sort around their braces changes, `case ` typed last, `consistent` and `rec` typed after
their form, a whole empty pair typed before a closer, the second `in` for `let x = 1 in _ in 2`, and the caret
inside a space after spacing. The numbers below are from before them.

## The laws

| Property | Cases | Read alike, before | Read alike, now | Excused, now | Thrown away, before | Thrown away, now |
|---|---|---|---|---|---|---|
| After one edit the program reads whole | 5,000 | 1,770 (748 excused) | 4,353 | 647 | 2,482 not finished before and after | 0 |
| Deleting or replacing a digit of a `let` changes only that | 100, four edits each | same | 100 | 0 | 0 | 0 |
| With a word changed, and changed back, it reads whole | 3,000 | 2,287 (182 excused) | 2,321 | 679 | 531 only checked for leftovers | 0 |
| Pieces in any order read whole, also after retyping | 2,000, compared twice | 1,949 cases (51 excused) | 3,899 of 4,000 | 101 of 4,000 | 0 | 0 |
| A random walk comes back from its term | 200 (88 drawn before) | 40 | 198 | 2 | 48 | 0 |
| A deletion removes just the selection | 1,000 | 1,000 | 1,000 | 0 | 0 | 0 |
| Action sequences leave settled code, ranges and probes | 1,000 | 1,000 | 1,000 | 0 | 0 | 0 |
| Copied fragments paste as typed | 1,331 | 800 | 800 (law unchanged) | 0 | 531 that both parsers refuse or that are unfinished | 531 |

"Any order" really is any order (more than three tokens and not entered from left to right) in 1,380 of
2,000 cases. It was 804.

## The exceptions

Each has examples in `Test_TypingOrder.misreadings`, which fail once it is no longer needed. A program can
have two of them, so the columns add up to a little more than the table above.

| Exception | One edit | Changed word | Any order | Example | Verdict |
|---|---|---|---|---|---|
| a loose delimiter | 553 | 655 | 10 | `let x = 1 in x` to `le x = 1 in x`; `(a, c)` with `(a` wrapped | mostly justified: a delimiter waits for the form that lost its keyword. It is the widest one. To be decided: `let x = 1 in _ in 2`, Backspace before `_`, where dev finds the second `in` |
| a rule of a case (F18) | 44 | 47 | 56 | `case ` typed before `a \| b => c end` | to be repaired: the program is right and shows errors |
| an item of a module or a signature (F18) | 10 | 13 | 3 | `module M = let x = 1 in M.x`, wrap `let x = 1` in `{` | to be repaired: an ordinary edit, wrong errors |
| a word of a type or a derivation (F18) | 12 | 13 | 25 | `= proof_of`, then `type t ` before it | tolerable, rare |
| an empty pair with a hole in it | 32 | 0 | 2 | `(` completed | to be repaired, harmless |
| two words that meet | 22 | 0 | 6 | `typ` typed before `fun t -> 1` | tolerable: tokens stay as they were typed |
| the rest of a decimal | 19 | 0 | 0 | `1.2` without its `1` | to be repaired |
| two symbols that meet | 8 | 0 | 0 | a pasted case brings `\|` beside `&&` | goes with #2695 |
| letters typed into a decimal | 3 | 0 | 0 | `fun ` typed into `1.2` | to be repaired, rare |
| a delimiter with a double | 0 | 0 | 2 | `let (a = 1, b = 2) = a in a`, its middle last | tolerable, rare |
| a walk loses a symbol in a type | | | | `:a i\|y*` loses its `\|`; 1 walk of 200 | to be repaired: dev keeps it |
| a walk loses a bracket in a type | | | | `:a b(:`; 1 walk of 200 | to be repaired: dev loses it too |
| a walk gains a blank after a closer | | | | `if)t` comes back as `if) t`; 0 at 42 | tolerable: dev does the same |
| a deletion that completes a `case` indents it | | | | seeds 67 and 81, 8 each; 0 at 42 | justified |
| spacing leaves the caret inside a space | | | | seed 18; Delete then raises | to be repaired: dev raises too |
| a wrapped blank is deselected | | | | `1 n`, select the blank, type `(`; seed 8 | to be repaired, small |

## Planted mistakes, one at a time

"In full" names the random laws. "Examples" are the fixed cases and the quick laws.

| Mistake | Noticed in full by | Noticed by examples | Not noticed by |
|---|---|---|---|
| Delete before a number does nothing | one edit, digit of a `let`, changed word, any order | 1 | action sequences |
| an `e` typed after a letter is dropped | all laws of typing | many | walks, selections, agent |
| changing a word does nothing | changed word | many | the others do not use it |
| a probe is lost when `3` is typed | both probe laws | 1 | the others have no probes, or do not compare them |
| new probes are lost in the assistant's splice | **no random law** | 1 | all random laws |
| one wrong sort beside an unfinished form | one edit, action sequences, changed word, any order, probes, histories, paste | many | digit of a `let` |
| one wrong sort in a finished program | the same, digit of a `let`, agent | many | selections, walks |
| a hole is lost on deleting | one edit, action sequences, changed word, probes, histories, selections, walks | many | any order, paste |
| Cut leaves the selection | selections | 3 | one edit, which deletes by key |
| deleting by word raises inside a token | selections, action sequences | 1 | one edit |
| a step to the right goes too far | selections, any order | **none** | one edit, changed word |
| what is pasted is not settled | one edit, any order, probes, histories, paste | many | changed word, selections |
| a list of three loses its last item when printed | agent, a large member | examples of larger programs | **the walks** |

The quick tests before this work noticed the same mistakes, except the step to the right, which only the full
run notices. The old laws were not run in full on them. The second reader's P3 (a gap stays after a
deletion) and P4 (operators are not regrouped) were not planted again: examples notice both, the one-edit law
did not.

## Left open

- "Read whole" is the same typing code from left to right. No edited program is compared with Menhir or run.
- The 531 pastes are refused as before.
- These numbers are from seed 42. The laws passed at 7, 17 and 73 as well before the last change (the wider
  "any order", the named faults and the exception for a wrapped blank); after it only at 42.
