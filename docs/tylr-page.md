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
