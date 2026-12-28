# Finished texts whose program is another one

From `finish/2888-judge`, on `origin/try/2888-with-2695` at **8f0af62508** (the whole text read after each edit
of a delimiter). "Program" is what Menhir's parser reads, "editor" the term that the editor holds. `[ ]` marks
what is typed, pasted or deleted last. 11,700 random histories: 20,958 finished states held, 115 hold another
program (91 of them kind 2). In progress.

All that was found on 14be59b671 (sections "Old state" below) is repaired, and so are 2,493 cases of a delimiter
deleted and typed again, or a wrap put on and taken off, on 47 programs.

## 1. A word is typed or pasted directly before a keyword, and they become one word (not on dev's list: see below)

| Then | Before it | Text | Editor |
|---|---|---|---|
| `fun t -> 1` | `[typ]` | `typfun t -> 1` | `typ` beside `fun t -> 1`, unfinished |
| `use 1 in 2` | `[pa]` | `pause 1 in 2` | `pa` beside `use 1 in 2`, unfinished |

Typed or pasted, the same. The same with a blank cut (`a module={}in 1` to `amodule={}in 1`). dev: not known, my
replay stops there because dev's text differs.

## 2. `()` keeps a hole

`(fix x->)` with the `)` wrapped and unwrapped, and other ways to `(())`: editor `((?))`, program `(())`. The
most frequent one. The smallest case is still to be found; dev has the hole in some of them too.

## 3. Between braces, a definition whose word gets free by a deletion waits for an `in`

| Text | Edit | Program | Editor |
|---|---|---|---|
| `{[x] let y=1}` | Backspace over `x` | `{ let y = 1 }` | `{ let y = 1  ? }`, unfinished |
| `{[x] type t=Int}` | Backspace over `x` | `{ type t = Int }` | `{ type t = Int  ? }`, unfinished |
| `module M = {[x] let y=1} in M.y` | Backspace over `x` | the same without `x` | the `let` is unfinished |

Held if the `x` is cut instead, and if it stands directly before the word (`{xlet y=1}`). dev: not known (its
replay stops earlier).

## 4. The two halves of `in` are not joined when a `)` between them is deleted

`let x = (1) i[)]n x`, Delete or Backspace over the `)`: program `let x = (1) in x`, editor `let x = (1) i (n x)`,
unfinished. Held for `(`, `[` and for a wrap around the `i`. The same with `end` and `then`. dev: not known.

## 5. Accepting what completion offers gives another program than the one that ran

| Text | Ran | Accepted | Runs then | dev |
|---|---|---|---|---|
| `(` | `(?)` | `()` | `()`, the unit | the same with Tab; accepting all: held |
| `let x = ( in x` | `let x = (?) in x` | `let x = () in x` | `let x = () in x` | held |
| `case x \|` | `case x \| ? => ? end` | `case x \|=> end` | `case (x \|=> ?) end`: one operator `\|=>` | held |
| `of_prop (a` | the derivation of `(a)` | `of_prop (a)end` | another term, printed alike | the same |
| `of_alfa_exp fun x` | likewise | `of_alfa_exp fun x-> end` | likewise | the same |

The examples you gave are held, by accepting all and by Tab, or nothing is offered: `(` before `1` in
`let a = 1 in a + 2`, `(` before `(a, c)`, `)` and `(` deleted in `let x : (a = b) = 1 in x`, and the three lines.

## 6. A crash, on dev too

`Assert_failure Tile.re:230` (`Tile.reassemble`, the shards of a tile out of order), in one random history of
eight edits with undo. Being reduced.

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
