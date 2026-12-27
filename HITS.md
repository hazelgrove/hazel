# Finished texts whose program is another one

From the search of `finish/2888-judge` on `origin/try/2888-with-2695` (14be59b671). "Program" is what Menhir's
parser reads, "editor" the term that the editor holds. In all of these the same text typed from left to right
is the program. In progress: more follow.

## 1. A definition between braces stays the one of an expression (not on dev)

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

## 2. A word that was read inside a derivation stays its keyword (dev too)

    type                          of_alfa_exp val
    select `of_alfa_exp `, delete val

- program: the variable `val`; editor: `of_jdmt val end end`. Also `of_alfa_typ rec`, `of_jdmt matched_sum`.
