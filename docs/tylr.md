# How tylr reads a keystroke

Type `let x = (1 + 2) in x` in an empty expression. Stop after `+`.
The editor has one hole, for the right operand. The type checker also needs
a body for the binding. Where does that second hole come from?

## What the editor keeps

A [segment](segments.md) is a list of pieces. The zipper splits that list
around the selection and keeps the surrounding levels and the caret position.
A **tile** groups the delimiters of a form. Each delimiter is a **shard**.
The three shards of a `Let` tile are `let`, `=` and `in`, numbered from zero.
Between each consecutive pair of present shards the tile holds a child segment.

Here are the keys that change the structure. In the middle column `¦` is the
caret and `?` is an implicit operand hole. The last column shows the copy
used to build the term, with spacing adjusted for readability.

| Last key | Zipper | Completed copy |
|---|---|---|
| e | `le¦` | `le` |
| t | `let¦?` | `let ? = ? in ?` |
| x | `let x¦` | `let x = ? in ?` |
| = | `let x =¦?` | `let x = ? in ?` |
| ( | `let x = (¦?` | `let x = (?) in ?` |
| + | `let x = (1 +¦?` | `let x = (1 + ?) in ?` |
| 2 | `let x = (1 + 2¦` | `let x = (1 + 2) in ?` |
| ) | `let x = (1 + 2)¦` | `let x = (1 + 2) in ?` |
| i | `let x = (1 + 2) i¦?` | `let x = (1 + 2) in ?` |
| n | `let x = (1 + 2) in¦?` | `let x = (1 + 2) in ?` |
| x | `let x = (1 + 2) in x¦` | `let x = (1 + 2) in x` |

Watch the two rows for `i` and `n`. Completion can already use the prefix
`i` to supply `in`. In the zipper, `i` is still a separate infix token.
Only at `n` does the parenthesized sum become the second child of `Let`.
The body stays to the right of the tile, even after the last `x`.

## Follow an edit in the code

Start at [Perform.go](../src/haz3lcore/zipper/action/Perform.re). For a
character it calls `Insert.go`, settles the edit, checks triggers such as
a written probe and can reformat the result.

1. **Which token?** At a boundary, `Insert.sibling_appendability` tries
   extending the left token first, then the right. At `t`, the name `le`
   becomes the opening shard of `Let`. For a new shard, look at
   `Zipper.find_missing_shard` for matches with unfinished tiles and
   `Zipper.typed_piece` for fresh pieces. The latter uses `Form.Expansion.typed`
   and `Form.classify_label`. Context matters even for a single character.
   `Zipper.place` checks for an open case when deciding how to read a bar.
2. **Which sort?** A tile's form and sort determine its **mold**, which
   describes its edges and the sorts inside it. In an expression, `Let`
   takes a pattern and a definition between its delimiters. The first `x`
   already has sort `Pat` before you type `=`. A later key can revise an
   earlier guess. Try `(a = 1)`. At `=`, the sort of `a` changes from `Exp`
   to `Label`. Follow `Settle.go` through `Zipper.settle` and
   `Relatives.settle` to `Segment.settle_reading`.
3. **Which holes?** A convex edge supplies an operand and a concave edge
   expects one. `Segment.Trim.regrout` fits the facing edges across spaces
   and comments. Two concave edges need an operand, as after `1+` at the
   end of the segment. Two convex edges need an operator, as between the
   numbers in `1 2`. Both kinds of hole are pieces called **grout**.
   They have ids, so a probe can follow a hole as you fill it. See
   `Insert.preserve_grout_id` and `Destruct.remove_selection` for how an
   id can pass to a token and back.

## Where the second hole comes from

[MakeTerm.semantic_source](../src/haz3lcore/lang/MakeTerm.re) clears the
suggestion buffer and rejoins the selection with its surroundings.
`CanonicalCompletion.for_make_term` completes that segment for reading.
At `+` it supplies `)`, `in` and a hole for the body. The zipper stays
as you left it. Try omitting `=` altogether in `let x 1 in x`. The tile
has shards 0 and 2. Completion uses the operator hole between `x` and `1`
to split the pattern from the definition.

Operators are still flat in a segment. `Segment.skel` skips whitespace and
comments and calls `Skel.mk` to group by precedence and shape. In
`1 + 2 * 3`, the product becomes the right operand of the sum.
`MakeTerm` uses masks from the completion records to remember which shards
and prefixes you actually typed.

To investigate a printing bug, start with
[the round-trip tests](../test/Test_RoundtripFuzz.re). `roundtrips` checks
that completion finishes every tile and printing recovers the original
text and pieces, ignoring grout, spaces it stands for and mold sorts.
For a bug that depends on the order of edits, see
[the typing-order tests](../test/Test_TypingOrder.re). They also try
deleting and retyping a character.
