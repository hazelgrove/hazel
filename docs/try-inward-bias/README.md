# A trial: the caret between two pieces indicates the inner term

For the branch `try/inward-bias` only. Preview: https://build.hazel.org/try/inward-bias/
"Today" is `finish/2782-equals`, which already indicates the label at `(b|=3)`.

![The caret at every position of f(x).a + g(b=3, n)](every-position.png)

## 1. What else goes by the indicated piece

Tried in the browser at `f|(1)`, `p|.a`, `p.a|`, `n|+2`, `(1|, 2)`, `(b|=3, c=4)`, `(n|:Int)`, `f|@<Int>`.

| | with the rule | |
|---|---|---|
| Inspector, highlight | the inner term; at a label the type of `p.a`, `M.x`, `M.T`, `b` | better |
| Go to definition | works at `f\|(1)`, `p\|.a`, `n\|+2`; today the caret stays where it is | better |
| Context menu | offers "Goto definition" there too; a slider at `(1\|, 2)` | better |
| Explain This | explains the variable or number; today the application, sum or tuple | mixed: the forms are what one looks up |
| Select term (Ctrl+D) | `n`, not `n+2` | matches the highlight |
| Probe, type probe, fold | on `n`, `p`, `1`. At `f\|(1)` the probe is on `f(1)` in both | worse for `p.a` and `n+m`: no position probes them, as a probe at a label does nothing |
| **Jump to a problem (Tab)** | **does not move** if the error is on a tight `+` or `.`: `1+2` or `p.a++"s"` where the type is wrong | **broken** |
| **Double click on `+` `,` `(` `.` `:`** | **selects the piece to the left**: `n` for the `+` of `n+2`. Triple click is as today | **worse** |
| Completion, typing | the same in the four cases tried | same |

The two broken ones ask "which caret position indicates this tile?", and now there may be none. The jump
(`Move.jump_to_id_indicated`) should then go to the tile's left side. The click should ask for the tile
under the mouse, not for the piece at the caret.

## 2. Terms that no caret position reaches

Written without spaces: `n+m`, `a::b`, `a==b`, `a;b`, `x|>f`, `(n,m)` without a space after the comma, `(n:Int)`,
`Int->Int`, `p.a`. An operator of two characters is still reached from its middle, as in `a+|+b`.
Applications, lists, `case`, `if`, `let` and `-n` keep a position. The parentheses show the type of `(n,m)`
and `(n:Int)`.

In the programs of `hazel-programs`, 288 of 20,259 terms are unreached, 20 today (without the positions
inside a token). 188 of the 268 new ones are projections, whose label now shows their type.

What could show the others: a space beside the operator (works now); the inspector showing the type of a term
that is selected whole; the inspector showing the operator under the mouse.

## 3. Tests that fail

23 of 7,075 quick tests, none repaired:

- 15 state the old rule itself (`Indication`: `1|+2`, `1|, 2`, `f|(1)`, `1|; 2`).
- 7 are double or triple clicks on `,` `+` `(` (`Editing.Selection`).
- 1 is the jump to a problem on a tight `::` (`Label Marks: Patterns`, "Cant_move").

## 4. How the rule is written, and its cost

`Indicated.inner(l, r)`: nibs that touch fit, so one is convex, the end of a term, and the other is concave and
takes that term as a part. The convex piece is the inner one. This replaces the special case for forms with a
concave left nib, and the one for a label's `=`.

Checked against the terms of the same programs: at 8,667 of 8,729 touching positions the indicated term is
a part of the other. The 62 others are where the info map has another shape than the tiles: the definition
sugar `f(x : T) =`, constructors in type sums (`Some(Int)`, one term), items of a signature before `;`, and some entries before a
comma (not looked into).

It looks at two pieces, so its own cost does not grow with the program. Finding the neighbours, as today,
takes 3.5 µs a call in a program of 150 lines. Asking the terms instead would need statics, which lag behind
the keys.
