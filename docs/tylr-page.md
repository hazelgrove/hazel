# How tylr reads a keystroke

## 1. Type `let x = (1 + 2) in x`

Start in an empty expression. These are the states after individual keys on both layout (`a0210c16fc`) and the printing row (`98e73c6581`). Below, unqualified behavior is the row's where they differ.

A **token** is a spelling such as `le`. Its **form** is `Tok("le")`. Adding `t` gives the first delimiter of `Compound(Let)`. Its full label is `let = in`.

A **mold** gives the result sort, the sorts between delimiters and the two outside edges (nibs). A convex edge supplies something. A concave edge expects something and carries precedence. Write V for convex and C for concave. Here `Let` is VC, produces an expression and encloses a pattern and an expression. Its body follows on the right.

A **tile** stores an id, form, sort, indices of present delimiters (shards) and a child segment between each consecutive pair present. Thus L01 holds `let`, the pattern and `=`. It lacks shard 2. The definition is still alongside it. P0 holds only `(` of `Parens` (VV, expression inside). An exposed inside edge is C.

A **segment** is a list of pieces. A piece is a tile, a secondary (space, newline or comment), a projector or grout. Grout is an implicit hole. Here `?` marks convex grout. The **zipper** splits the pieces around the caret `¦` and selection and keeps the enclosing tiles and their siblings. It can also point inside a token.

The last column shows the **term** read after completing a copy. It uses ordinary notation for `Let`, `Parens` and `BinOp`. Each `?` there is an `EmptyHole`. Ignore spacing in that column. Single names are variables and numbers are atoms. In the change column E and P mean expression and pattern sorts. Spaces are `·`.

|Key|Zipper printed with holes|Change|Completed reading|
|---|---|---|---|
|l|`l¦`|l VV E|`l`|
|e|`le¦`|le VV E|`le`|
|t|`let¦?`|L0, lacks = in|`let ? = ? in ?`|
|·|`let ¦?`|space|`let ? = ? in ?`|
|x|`let x¦`|x VV P|`let x = ? in ?`|
|·|`let x ¦`|space|`let x = ? in ?`|
|=|`let x =¦?`|L01|`let x = ? in ?`|
|·|`let x = ¦?`|space|`let x = ? in ?`|
|(|`let x = (¦?`|P0|`let x = (?) in ?`|
|1|`let x = (1¦`|1 VV E|`let x = (1) in ?`|
|·|`let x = (1 ¦`|space|`let x = (1) in ?`|
|+|`let x = (1 +¦?`|Plus CC E|`let x = (1 + ?) in ?`|
|·|`let x = (1 + ¦?`|space|`let x = (1 + ?) in ?`|
|2|`let x = (1 + 2¦`|2 VV E|`let x = (1 + 2) in ?`|
|)|`let x = (1 + 2)¦`|P01 owns sum|`let x = (1 + 2) in ?`|
|·|`let x = (1 + 2) ¦`|space|`let x = (1 + 2) in ?`|
|i|`let x = (1 + 2) i¦?`|TokInfix i CC E|`let x = (1 + 2) in ?`|
|n|`let x = (1 + 2) in¦?`|L012 owns definition|`let x = (1 + 2) in ?`|
|·|`let x = (1 + 2) in ¦?`|space|`let x = (1 + 2) in ?`|
|x|`let x = (1 + 2) in x¦`|x VV E|`let x = (1 + 2) in x`|

At `+` the zipper has one hole. The copy adds `)`, `in` and the body hole. At `i` it already reads `in`. Only at `n` does the definition become the second child.

## 2. Four decisions

Follow `Perform.go` under `src/haz3lcore/zipper/action`. For an ordinary character it runs `Insert.go`, settles the edit, checks triggers such as a written-out probe and settles their changes. Deletion starts at `Destruct.go`. Completion runs when a reader asks for the result.

**1. Which form?** At a boundary `Insert.sibling_appendability` tries the left token first, then the right, with `Token.is_potential_token` and delimiter exceptions. Inside a token insertion can split it. For a new shard `Zipper.find_missing_shard` searches local missing delimiters in order. An ambiguous later delimiter may have to match the first request. Otherwise `Insert.insert_shard_core` uses `Form.Expansion.typed` and `Form.classify_label`. They have the local and parent sorts and a check for an enclosing or preceding open case. Type `case a | b => c end`. The bar starts a `Rule` tile with `=>`. Type just `a | b => c end` and the bar stays a single token.

**2. Which mold?** Classification gives a first sort. `Tile.mold` looks up `Form.mold_of(form, sort)`. The tables are `Form.rows_of` and `get_atomic_form`. Even the family can change. In `a(` the left operand makes the parentheses `Ap`, with a C left edge. In `(a` they are `Parens`.

On the row `Settle.go` tries a token merge and rescans for separated shards around the caret. `Relatives.settle` gives `Segment.settle` the old and new programs. At each changed level it remolds the affected suffix from left to right. It checks children against their former place and sort. `Segment.remold_tile` uses sort and, for competing candidates, fit against the preceding edge. One decision looks ahead. Type `(a = 1)`. At `=`, `remold_operand` changes the earlier `a` from Exp to Label. `Relatives.set_free` can release stranded delimiters and cause another pass.

**3. Which holes?** `Zipper.regrout` works through relatives, including ancestors. At each junction `Segment.Trim.regrout` considers two facing shapes across secondary pieces and existing grout. V against C needs none. Two C edges need a VV operand, as after `1+` at the segment boundary. Two V edges need a CC operator, written `~` here. `a b` holds `a ~b` and reads as a `MultiHole`. Trim merges holes or changes their shape. `Relatives.regrout` handles the split at the caret. A new hole normally goes to its right, but goes left on splitting a token. `Reassociate.go` then checks whether separated delimiters can be joined.

Type `11`, Left, Space. The result is `1~¦1`. Type `+` and get `1 +¦1`. The row stores `spaces = 1` on that hole. Filling or removing redundant grout returns its `Grout.owed_spaces`. Deleting it discards them.

Layout instead distributes repair across Insert and Destruct, uses `Zipper.remold_regrout` with a window of changed pieces when possible and `rescan_reassemble`, and tracks one `Grout.suppressed_space` id.

**4. What does it mean?** `MakeTerm.semantic_source` rejoins the selection and drops suggestion buffers. The row's `CanonicalCompletion.for_make_term` completes this whole segment at Exp with space debts cleared on the copy. Layout's `semantic_segment` uses `for_editor` at the root sort with `ItemSpans` and cached `complete_items`, widening across item boundaries when needed.

`complete_segment_deep` descends into children and partitions levels by lines. Within a partition it completes one tile and reconsiders the result. A typed prefix can locate a delimiter. A unique compatible operator hole can locate one too. In `let x 1 in x` the tile has shards 0 and 2 with one child containing `x ~1`. The copy splits it at `~` into pattern and definition. Other evidence includes where a sort stops fitting and the extent of a closer's left operand.

`Segment.skel` skips secondaries. `Skel.mk` groups by shape, precedence and chaining. Thus `1 + 2 * 3` has multiplication on the right of addition. `MakeTerm.go_impl` reads the completed structure with masks from `shard_records`. These preserve the actual shards and absorbed prefixes for printing. The display uses `derive_insertions` to locate suggestions. Only an action such as `materialize_one` commits a suggestion.
