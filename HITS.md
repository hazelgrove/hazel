# Finished texts whose program is another one

From `finish/2888-judge`, on `origin/try/2888-with-2695` at **8f0af62508** (the whole text read after each edit
of a delimiter). "Program" is what Menhir's parser reads, "editor" the term that the editor holds. 11,700 random
histories: 20,958 finished states held, 115 hold another program (91 of them kind 1). In progress.

All that was found on 14be59b671 ("Old state" below) is repaired, and so are 2,493 cases of a delimiter deleted
and typed again, or a wrap put on and taken off, on 47 programs.

| | Do | Text | Editor | dev |
|---|---|---|---|---|
| 1 | type `()`, select the `)`, type `(` | `(())` | `((?))`: a hole for the unit | the same |
| 2 | type `let x = 1 i)n x`, Backspace over the `)` | `let x = 1 in x` | `let x = 1 i (n x)`, unfinished | **held**, not between brackets |
| 2 | the same with a wrap: `module Int={}in 1`, `i` wrapped in `[ ]`, `[` deleted, then `]` | the first text | `i` beside `n` | **held** |
| 3 | type `use 1 in 2`, type or paste `pa` before it | `pause 1 in 2` | `pa` beside `use 1 in 2` | the same |
| 3 | type `fun t -> 1`, type or paste `typ` before it | `typfun t -> 1` | `typ` beside `fun t -> 1` | the same |
| 4 | type `{x let y=1}`, Backspace or Delete over the `x` | `{ let y=1}` | the `let` waits for an `in` | the same |
| 4 | type `{typetype T((t))=Int}`, Delete over the first `type` | `{type T((t))=Int}` | `{ type T((t)) = Int ? }` | **held** |

- 2 is not in the rule but in the joining of words: the two halves of `in`, `end`, `then`, `true` stay two tokens
  when the bracket between them goes. Held for `(` or `[` between them.
- 4: held if the `x` is cut, was typed after the rest, or stands directly before the word. The text after the edit is finished, so the
  whole should be read; either the `x` does not count as an edit of a delimiter, or the `let` keeps its form.

## 5. Completion: another program after accepting than the one that ran

| Text | Accept | Ran | Runs then | dev |
|---|---|---|---|---|
| **select `if a`, type `(`, press Tab** | Tab | `(if a ...)` | `(then )`: **the code is lost** | the same |
| the same with `[let x = 1]` (`[in ]`), `(hint)`, `(let x = 1 i)` (`(n)`) | Tab | | | the same |
| `(`, `f(`, `let x = [` | all, Tab | `(?)`, a hole | `()`, the unit | all: held; Tab: the same |
| `let x = ( in x` | all | `let x = (?) in x` | `let x = () in x` | held |
| `case x \|` | all | `case x \| ? => ? end` | `case (x \|=> ?) end`: one operator `\|=>` | held |
| `of_prop (a`, `of_alfa_exp fun x`, `of_jdmt val` | all, Tab | the derivation lacks its `end` | it has it | the same |
| `type t=Int=1 in 1`, `type` deleted | all, Tab | `t = (Int = 1) in 1`, the number | `type t = (Int=1) in 1`, a label | not known |
| `module M:Int={1} in 1`, `module` deleted | all, Tab | the number 1 in brackets | the module `{1}` | not known |

After the wrap the selection stays, and what Tab types (`CompletionQuery.tab_action`) goes over it.

The examples you gave are held, by accepting all and by Tab, or nothing is offered: `(` before `1` in
`let a = 1 in a + 2`, `(` before `(a, c)`, `)` and `(` deleted in `let x : (a = b) = 1 in x`, and the three lines.

## 6. A crash after an undo, on dev too

Type `[a`, delete the `[`, undo, type `f(` before the `[`: `Invalid_argument "List.init -1"` (Ancestor.re:74).
Type `/`, wrap it in `{}`, delete both, undo twice, type `(1` after it, delete the `{`: `Assert_failure Tile.re:230`.

Cause: `Destruct.capture` stores the id of the deleted tile in `Grout.grout_cache`, for the next hole that is made.
Undo brings the tile back and leaves the id stored, so the next hole gets an id that is in use, and the two are
then taken for shards of one tile. Clearing the stored id at an undo (or at the end of each action) repairs it.

# Old state (14be59b671), repaired by 8f0af62508

### B. Wrong partners: yes, reached, with every form complete

No form lacks a delimiter and none is left over, so nothing is read anew, and one text has two programs, which
depend on the order of two deletions. Menhir refuses these texts (it wants the brackets), so the other reading
is the one of the same text typed from left to right.

| Type | Delete `)`, then `(` | Editor | Typed from left to right, or `(` deleted first | dev, either order |
|---|---|---|---|---|
| `fun x : (Int -> Int) -> x` | `fun x : Int -> Int -> x` | `fun x : (Int -> Int) -> x` | `fun x : Int -> (Int -> x)` | the editor's |
| `fix f : (Int -> Int) -> f` | `fix f : Int -> Int -> f` | `fix f : (Int -> Int) -> f` | `fix f : Int -> (Int -> f)` | the editor's |
| `let (x = y) = 1 in 2` | `let x = y = 1 in 2` | `let (x = y) = 1 in 2` | `let x = (y = 1) in 2` | the editor's |
| `let x : (a = b) = 1 in x` | `let x : a = b = 1 in x` | `let (x : a = b) = 1 in x` | `let x : a = (b = 1) in x` | the editor's |

(Of these the two with `let` are finished programs; the `fun` and `fix` texts, and the next, are not, though the
editor held every form complete.)

And `hint (test a end) test b end`, either bracket first: `hint test a end test b end` keeps `test a end` as the
hint. Typed, the `hint` takes the first `test`.

The two are the delimiter of a form and the same symbol as an operator (`=` of a label, `->` of a type), or as the
first word of another form (`test`). The rule cannot see it from what is missing: it has to compare with the
reading from left to right whenever such a symbol becomes free.

### 1. A definition between braces stays the one of an expression (not on dev)

    type                          module M={let x=1}in 1
    select `module M={`, delete   let x=1}in 1
    type `module M={`             module M={let x=1}in 1

- program: `module M = { let x = 1 } in 1`
- editor: `module M = { let x =  1 } in 1   ?` (the `let` waits for an `in`, the program is unfinished)
- dev: the program

Also if `module M={` is pasted, with `type t=Int` or `module N=1` for the `let`, and with only the `}` cut and
typed again elsewhere. `let x=1}in 1` typed first and `module M={` before it: the same here, and dev has it too.
`use{let x : Int}in 1`, `use{` deleted and typed again: `use ({ let  x; Int } = in; 1 )  ?` (dev wrong too, otherwise).

Why it is not read anew: `can_be_finished` counts what the forms lack by the label they have now. The `let` was
opened as an expression's and lacks `in`, which nothing can supply, though between braces it needs none.

### 2. A word that was read inside a derivation stays its keyword (dev too)

    type                          of_alfa_exp val
    select `of_alfa_exp `, delete val

- program: the variable `val`; editor: `of_jdmt val end end`. Also `of_alfa_typ rec`, `of_jdmt matched_sum`.
