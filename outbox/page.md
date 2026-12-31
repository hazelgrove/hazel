In `let id : a -> a = fun x -> x in id(1)`, put the caret just before the last `id`. Press F8. Now it reads `id«@<Int>»(1)`. Right five times puts you after the I. Walk out into the argument. Replace 1 with true. The result is true and the gray text becomes `@<Bool>`. Walk back, select Bool and type Int. All of `@<Int>` is yours. Hazel marks true. Undo once and the mark goes away. Press F8 again at id. You have `id(true)`. Save and reopen it. It still says `id(true)`.

Here « » delimit gray text. P means (x=Int,y=Int), add takes P, first takes two types in one group, k takes two successive groups. Rows show the proposed behavior, including future holes, binders, results and modules.

| Before | Shown | Edit → what remains |
|---|---|---|
| `id(1)` | `id«@<Int>»(1)` | paste Int over Int → `id@<Int>(1)` |
| `Some(3)` | `Some«@<Int>»(3)` | 3 to true → `Some«@<Bool>»(true)` |
| `None : Option(Int)` | `None«@<Int>» : Option(Int)` | cut gray → original |
| `id(?) + 2` | `id«@<Int>»(?) + 2` | 2 to 3 → `id«@<Int>»(?) + 3` |
| `first(1,"a")` | `first«@<Int,String>»(1,"a")` | String to Bool → `first@<Int,Bool>(1,"a")` |
| `k@<Int>(1,true)` | `k@<Int>«@<Bool>»(1,true)` | cut gray → given Int stays |
| `k(1,true)` | `k«@<Int>@<Bool>»(1,true)` | Bool to Int → `k@<Int>@<Int>(1,true)` |
| `id([1])` | `id«@<[Int]>»([1])` | delete n → `id@<[It]>([1])` |
| `id(Some(1))` | `id«@<Option(Int)>»(Some«@<Int>»(1))` | inner Int to Bool → outer `«@<Option(Bool)>»` |
| `(id(1),id(2))` | `(id«@<Int>»(1),id«@<Int>»(2))` | hide first → second stays gray |
| `let id : a -> a` | `let id : «poly a -> »a -> a` | edit binder → written poly and matching typfun |
| `(1,2) : P` | `(«x=»1,«y=»2) : P` | x to u → `(u=1,2) : P` on hiding |
| `(x=1,2) : P` | `(x=1,«y=»2) : P` | paste y over y → `(x=1,y=2) : P` |
| `[(1,2)] : [P]` | `[(«x=»1,«y=»2)] : [P]` | 2 to 3 → both stay gray |
| `add(1,2)` | `add(«x=»1,«y=»2)` | paste x over x → `add(x=1,«y=»2)` |
| `add(id(1),2)` | `add(«x=»id«@<Int>»(1),«y=»2)` | cut type group → `add(«x=»id(1),«y=»2)` |
| folded `id(1)` | unfold, then `id«@<Int>»(1)` | fold again → folded `id(1)` |
| probe on id in `id(1)` | `id«@<Int>»(1)` | 1 to 2 → same probe, new run |
| result `Some(1)` | `Some«@<Int>»(1)` | copy → `Some@<Int>(1)`, typing disabled |
| `let n : ? = 1` | `let n : «Int» = 1` | accept → `let n : Int = 1` |
| `fun (x : ?) -> x` | `fun (x : ?) -> x` | no evidence, write Int → `fun (x : Int) -> x` |
| `fun (x : ?) -> (x+1,x++"")` | error at ?, Int or String | choose Int → mark string use |
| `show(3)` | `show(«ShowInt, »3)` | change module → `show(Hex, 3)` |
| `show(3)`, two matches | error at call, ShowInt or Hex | choose Hex → `show(Hex, 3)` |

**Two laws.** Write the offered text unchanged and the types, marks, elaboration and result stay the same, up to hole names. Leave it gray and those four are exactly those of the program with the gray removed. A conflict gives an error and a choice of partial solutions. Choosing one adds information. A cast with no spelling, or a private type with no name here, is explanation only.

**One rule for editing.** Ask at a term for a place, writable text and its origin. Put real pieces in the zipper. Mark their ids in that editor. Commit the smallest independently writable group touched, including punctuation. One label stands alone. A later type group needs its predecessors or it would fill the wrong slot. An untouched group follows its term id until hidden, the term disappears or inference stops supplying it. No global switch. F8 at the term or inside the gray closes it. Moving away leaves it open. A small ⋮ above the indicated token takes no columns. Results and inspectors get selection and copy only.

**What I tried.** With one marked group in a scratch editor, arrows crossed even the middle of @<. Selecting the tile copied @<Int>. Cutting left id(1). Typing x gave Ixnt and one undo brought Int back. Spacing kept the group and a probe kept its id. Raw save and the assistant included it. Removing the marked pieces first gave id(1) in saved text, a reopened share and assistant context. Completion found no entry inside gray. Use ordinary completion after the first edit. Paste and reading copied text make ordinary pieces. Reparse and format the source without gray. Toggling never enters history. The small trial added no inference or extra walk per arrow, one segment walk and caret restoration per projection, and no extra solve on an outside edit. Use the existing printer and caret rules.

**Questions**

* At `add(1,2)`, open both labels from either value? I recommend both, with independent edits.
* After changing 1 in `id(1)`, keep the old gray during the typing delay? I recommend refreshing with the other type information.
* At `id«@<Int>»(1)`, should Enter accept unchanged gray? I recommend Enter at a solved hole only, to keep newline available inside a type.
