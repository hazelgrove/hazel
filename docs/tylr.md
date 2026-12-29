# How the editor reads keys

This page explains what the editor stores and what it reads as a program, so that you can decide three things: whether holes stay in the stored text, which of Andrew's six drafts to take up, and later whether indentation gets a meaning.

I ran every program here with the keys given and the settings of the app, on two versions. *Layout* is the branch at `a0210c16fc`. *The row* is `origin/try/print-row-final` at `98e73c6581`. Neither contains the other. Unless the text says otherwise, both behave the same. Function names are those of layout. The reference with more detail is `docs/tylr-page.md`.

In the programs, `¦` is the caret, `↵` is Enter, `·` is a space where one could miss it, and `?` and `~` are the two kinds of hole that the editor adds.

## 1. One program, key by key

Type `let x = (1 + 2) in x` into an empty expression.

### Key l

`Perform.go` handles every edit. For a character it calls `Insert.go`. There is no word beside the caret yet, so `Insert.go` makes a new piece:

```
l     Tile { id: 1, form: Tok("l"), sort: Exp, shards: [0], children: [] }
```

A *tile* is one occurrence of a syntactic form. Its *shards* are the delimiters of that form which are present, by index. A one-word form has one shard, 0. A list of tiles is a *segment*. Spaces, line breaks and comments are pieces of the segment too.

The editor holds a *zipper*: the pieces left of the caret, the pieces right of it, the selection, and the same for each tile around the caret.

### Key e

The editor must decide whether `e` starts a new tile or extends `l`. This is the first of four decisions: **which form**. `Insert.sibling_appendability` makes this part of it. It asks `Token.is_potential_token` whether the left neighbor followed by the character is a possible token, here `le`. If not, it asks the same for the character followed by the right neighbor. Apart from exceptions for brackets and for a right neighbor with several delimiters, only the spelling counts, not the program around it.

`le` is possible, so the tile gets the new form and keeps its id 1.

### Key t

`let` is a possible token as well. It is also the first delimiter of a form with three. `Insert.expansion` finds this, and the tile becomes:

```
let   Tile { id: 1, form: Let, sort: Exp, shards: [0], children: [] }

      the form has the delimiters   let   =   in
      their indices                  0    1    2
      present                        0
```

The delimiters 1 and 2 are missing. The tile does not store this. `Tile.missing_shards` computes it from the form.

The form is decided with the last letter of the word. Before `t` there was a variable `le`. After it there is an unfinished `let`, whatever you meant.

**Which holes.** The tile has a *shape*: what its left and right edges are. An edge is *convex* if the form is finished there, and *concave* if it needs an operand there. A `let` is convex on the left and concave on the right, because its body follows. A variable is convex on both sides. `+` is concave on both sides.

After `let` nothing follows, so its right edge has no operand. The editor puts a piece there:

```
let¦?      Tile #1 (let, shards [0])   Grout { id: 2, shape: Convex }
```

*Grout* is the name in the code for a hole that the editor adds. It is a piece of the segment like any other. A `?` that you type yourself is an ordinary tile.

`Segment.Trim.regrout` decides this for each pair of neighboring tiles, ignoring spaces:

|Right edge of the left tile|Left edge of the right tile|Added|Example|
|---|---|---|---|
|convex|concave|nothing|`1` before `+`|
|concave|convex|nothing|`+` before `2`|
|concave|concave|operand hole `?`|`1+` at the end; an empty program|
|convex|convex|operator hole `~`|`1 2`, held as `1 ~2`|

The two ends of a segment count as concave. The rule sees shapes only. It does not see sorts or types.

**What it means.** The zipper now holds a tile that is not finished. Evaluation, types and the probes need a complete program. The editor makes a copy and completes the copy. `CanonicalCompletion` does this and `MakeTerm` turns the result into a term:

```
zipper        let¦?
copy          let ? = ? in ?
term          Let(?, ?, ?)
```

The first `?` in the copy is hole 2 from the zipper. The other two exist only in the copy and get new ids for each reading. The zipper is not changed. The app shows the added delimiters `= in` in a chip. Tab puts the next of them into the zipper.

So there are two kinds of hole. The zipper stores a hole where a shape needs one. The copy has more, where a missing delimiter would need one. This difference matters again in section 4.

### Key space

`let ¦?`. The space goes before the hole. The caret stays after the last typed character and the hole stays after the caret.

### Key x

**Which sort and shape.** The new `x` could be an expression, a pattern or a type. `Relatives.sort` decides: it takes the nearest tile to the left and asks which sort its right edge expects. If there is no tile to the left, it takes the sort of the enclosing place. Here the nearest tile is `let` with shard 0, and it expects a pattern.

```
x     Tile { id: 2, form: Tok("x"), sort: Pat, shards: [0], children: [] }
```

The hole is gone, and the tile has the id of the hole. `Insert.preserve_grout_id` does this: a new piece next to a hole takes over its id. A probe that stood on the hole now stands on `x`.

The code calls sort and shape together the *mold* of a tile. An edit can change the molds of tiles that it does not touch. `Segment.remold` goes through the segment again from left to right after each edit.

### Key =, after a space

`let` waits for a `=`. `Zipper.find_missing_shard` finds it. It looks through the unfinished tiles beside the caret, then through those around it. The new `=` is therefore no operator, but shard 1 of tile 1:

```
let x =   Tile { id: 1, form: Let, shards: [0, 1],
                 children: [ [space, x, space] ] }
          Grout { id: 12, shape: Convex }
```

What stands between two present shards becomes a *child*. This is the first point where the stored structure contains `x` within the `let`.

This is the second part of the first decision. A word that an unfinished form waits for goes to that form before it can start one of its own. Some words, such as `->`, belong to several forms, or can start one. They go only to the innermost waiting form.

### Key (, after a space

`(` starts a form with two delimiters. There are two such forms, and the shape decides between them:

|Text|Form|Shape|Why|
|---|---|---|---|
|`let x = (`|`Parens`|convex, convex|an operand is expected here|
|`f(`|`Ap`|concave, convex|an operand stands to the left|

`Segment.remold_tile` chooses. Where a form has several candidates, it takes one whose left edge fits the edge before it. `f (1` with a space is an application too, because spaces are ignored.

The tile takes the id 12 of the hole. A new hole 15 follows, and the `1` takes that id at the next key.

### Key +, after 1 and a space

`+` has two concave edges. The `1` fills the left one. The right one gets a hole:

```
zipper    let x = (1 +¦?        #1 let…=   #12 (   #15 1   #20 +   #21 ?
copy      let x = (1 + ?) in ?
term      Let(x, Parens(1 + ?), ?)
chip      ) in
```

The segment is flat here. The `(` has no `)`, so it has no child. The pieces `(`, `1`, `+` and `?` are siblings of the unfinished `let`. That `1 + ?` belongs into the parentheses is only known in the copy.

This is the **fourth decision** in full: *what the program means*. `CanonicalCompletion` has to choose a place for each missing delimiter. It uses the following evidence, the strongest first:

1. You have typed the beginning of the delimiter, such as `i` for `in`.
2. There is exactly one operator hole that fits. The delimiter takes its place, because it has the same shape.
3. The sort changes there, such as from a pattern to an expression.
4. Another delimiter closes the space where it can stand.
5. A line begins that is not indented deeper, or a blank line follows.
6. Otherwise it goes to the end.

Here the last case applies, to `)` first and then to `in`. The inner form is completed before the outer one.

`Skel.mk` then groups the complete segment by precedence, and `MakeTerm` builds the term. This is where `1 + 2 * 3` becomes a sum. The zipper does not store precedence groups.

### Keys 2 and )

`2` takes the id 21. `)` is the missing shard 1 of tile 12. The tile is now complete and holds the sum as its child:

```
(1 + 2)   Tile { id: 12, form: Parens, shards: [0, 1],
                 children: [ [1, space, +, space, 2] ] }
```

It is still a sibling of `let x =`, not its child.

### Key i, after a space

```
zipper    let x = (1 + 2) i¦?      #28 i, concave on both sides   #29 ?
copy      let x = (1 + 2) in ?
```

`i` at the start of an expression is a variable. After a finished operand it is stored as an operator, because some delimiters that stand there begin with `i`. This happens in `1 i` too, where nothing waits for `in`. The copy reads it as `in` only because `let` waits. This is evidence 1 of the list.

### Keys n, space, x

`in` is the missing shard 2. The definition becomes the second child of tile 1. The body stays outside, because it stands to the right of the last delimiter:

```
Tile { id: 1, form: Let, shards: [0, 1, 2],
       children: [ [space, x, space], [space, (1 + 2), space] ] }
space
Tile { id: 29, form: Tok("x"), sort: Exp, shards: [0] }
```

The body hole had the id 29 since the key `i`, and `x` takes it.

The four decisions run in this order at each edit, but the first three change the zipper and the fourth changes only the copy. A wrong guess in the fourth is gone with the next key. A wrong guess in the first three has to be found and undone by a later edit.

## 2. Where each decision surprises

### Which form: a | b typed before case

The bar of a rule is a delimiter only inside a `case`. When `|` is typed, `Insert.expansion` looks for an open `case` and otherwise makes a one-word tile.

|Keys|The bar is|Read as|
|---|---|---|
|`case a\|b`|shard 0 of a rule, which waits for `=>`|`case a \| b => ? end`|
|`a\|b`, Left three times, `case `|the word `\|`, as before|a `case` on `a\|b`, which is a hole with two parts|

The text is the same, `case a|b`. Nothing looks at the form of the bar again when the `case` appears. Remolding changes the sort and shape of a tile, but not the word in it to a delimiter.

The spelling has the same effect in `1+-2`. The token `+-` is possible, so `-` extends `+`, and the program is a hole with two parts. `1 + -2` is a sum.

### Which sort: a later key changes an earlier tile

Type `(a = 1)`. At `(a`, the `a` is an expression. At `=`, `Segment.remold` finds an `=` of a labeled tuple after it and gives `a` the sort Label. A decision about a tile can therefore depend on the tile after it. The rule "nearest tile to the left" from section 1 has this exception.

### Which holes: a hole that replaces a space

Type `11`, Left, Space. You see `1 1`. The segment holds this:

```
1    Grout { id: 2, shape: Concave }    1        no space
```

The editor does not store the space that you typed, because the hole takes one column and looks like it. In `1 2`, typed straight, there is a real space and then a hole. The same picture has two representations.

If you now type `+`, the hole is no longer needed and the space has to return: `1 +1`. Layout remembers the debt in one global variable, `Grout.suppressed_space`, which holds the id of one hole. The row stores a count, `spaces`, in each hole.

### What it means: 1 i 2 inside a let

|Text so far|Read as|
|---|---|
|`let x = 1 i 2`|`let x = 1 in 2`|
|`let x = 1 i 2 in x`|a `let` whose definition is a hole with the parts `1` and `2`|
|`let x = f 2`|`let x = f in 2`|
|`let x = 1 z 2`|`let x = (hole with three parts) in ?`|

In the first row the copy takes `i` for a started `in`. The written `in` ends that reading. In the third row there is one operator hole, and the `in` takes it. In the fourth row there are two, so none of them is chosen. A single key in the middle of an unfinished `let` can thus change the reading of all that follows.

## 3. Rules that hold, and where they do not

The tests compare many generated programs and edits. I ran the suites named here, and all pass. The failures below are programs that they leave out, list as exceptions, or did not hit.

### Every state can be read

After any key, the copy is complete, and the term printed back gives the text that you typed. `Test_RoundtripFuzz` checks this after random edits. Because of this rule the program can run while you type.

It does not hold for `{let x=1 2}`. The hole between `1` and `2` separates two members of a module. The term knows only that there are two members, and prints a `;` between them. The test does not type braces. On layout, `case 1↵↵| 2 => 3` fails too: `end` goes before the blank line, and the bar and arrow after it are lost in the printed term. The row passes this one. The row fails when you delete the `l` of `let x = 1 in x`, where layout passes.

### Reading a part gives the same as reading everything

Layout keeps the terms, types and measurements of the parts of a program that an edit did not reach. `Test_CompletionLaw` and `Test_IncrementalLaw` compare this with a fresh reading. I know no program where it fails. It matters for a change of the holes, since every function that keeps results by piece or by id would have to keep this rule.

### The same text is the same program

This rule does not hold. The row has a test for it, `Test_TypingOrder`, with a list of exceptions. Layout has none for typing in different orders. These are the smallest failures I found, all on both versions:

|Text|One way to type it|Another way|Difference|
|---|---|---|---|
|`case a\|b`|straight|`a\|b`, then `case ` before it|a rule, or no rule|
|`(1↵··2`|`(1↵··2`|`(1↵2`, Left, two spaces|`(1 ~ 2)`, or `(1) ~ 2`|
|`f@<a> >a`|straight|delete and retype the first `>`|the application ends at the first `>`, or at the second|

The second one is about holes. The two segments are:

```
(1↵··2 typed straight        (  1  ↵  space  space  ~  2
(1↵2, Left, two spaces       (  1  ↵  ~  space  space  2
```

The spaces count as indentation only up to the hole. In the first segment the second line is indented by two, so it belongs to the parentheses. In the second segment it is indented by zero, so the `)` goes before it. A saved program keeps the difference, because the saved text has a sign for the hole.

There is one case where even the saved text is the same. On layout, `{let x = 1↵let y = 2}` and the same with two more spaces before the second `let` have equal saved texts after the `}`, because layout then corrects the indentation. In the first the second `let` is a member. In the second it is an expression that waits for `in`. The `;` decides it: with `1;` both give two members.

### Undo gives back the same state

This holds, because undo restores the stored state and does not run an edit backwards. Deleting and retyping a character is not undo, as the last line of the table shows.

## 4. What depends on a hole being in the text

If the zipper no longer stored holes, they would be computed from it for display. `Segment.Trim.regrout` shows that shapes are enough to say where one is needed. These five things use more than that.

### The id, and with it the probe

A probe is stored under the id of a piece. The hole has an id, and the next piece takes it over.

|Keys|The probe then stands on|
|---|---|
|`1+`, probe, `2`|`2`|
|then Backspace|the hole again|
|`let x = `, probe, `1 + 2`|`1`|
|`let x = `, probe, `(1 + 2)`|`(1 + 2)`|

The last two show what the rule is. The probe follows the first token typed into the hole, not the place that the hole stood for. With `(`, the token happens to become the whole definition.

A computed hole needs an id that is computed too. Type errors, the cursor inspector and test results find a hole in the same way.

### Where the caret can stand

In `1+` there are two positions after the `+`, before and after the hole: `1+¦?` and `1+?¦`. They have the same place in the text. Right moves from one to the other. In `1 2` there are also two positions between the space and the `2`, one on each side of the `~`.

Without a stored hole there is one position for each place in the text.

### Selecting the hole

In `1+`, Shift-Right selects the hole alone. If you then type `2`, the selection is deleted first, so `2` gets a new id, and a probe on the hole is lost. The result is `1+2` as without a selection. I found nothing else that needs this selection.

### Which space is meant

Two effects are shown in sections 2 and 3. The hole can stand for a space that is not stored (`11`, Left, Space). And the position of the hole among spaces changes how a line is read (`(1↵··2`).

There is a third one, which is what you see near the caret. Type `(  )` and Left twice. The hole stays where it was put: `(? ¦ )`. If you type `1` there, it goes to the caret, and the hole at the left is removed: `( 1¦ )`. The editor shows one place and uses another.

### Saved text

`Printer` can write a hole as `¿` or `⧖`. The slides are saved in this way, so `1+` is saved as `1+¿`. Without the signs, the text is parsed again, and the holes appear by the rule for shapes. They can then stand at another place among the spaces, as in `(1↵··2`.

### The rest

|Part|Use of the stored hole|Needed instead|
|---|---|---|
|`MakeTerm`|the id of an empty hole in the term|a computed id, the same in term, types and display|
|`Measured`|a hole is one column wide|a rule where a hole has width|
|`EmptyHoleDec`|draws at the measured place|the computed place|
|`CompositionGo`|the assistant edits pieces and can name a hole|a target that is a place|
|`PersistentZipper`|old saved zippers contain holes|a reader that drops them|
|`Indentation`|a line with only an operand hole counts as content|the same test on the computed hole|

## 5. The drafts, by the question they answer

I ran each draft except #2888, which is contained in the row. They ran with the settings of the tests, in which the editor indents less by itself. The conflicts are those of a trial merge with layout.

|Draft|Question|Files in conflict|Conflicts|
|---|---|---|---|
|#2406|does the zipper store holes|55|188|
|#2888|when is an edit finished|36|87|
|#2137|may an earlier word become a delimiter|5|9|
|#2695|where does a token end|0|0|
|#2398|what may be added to the copy|37|118|
|#3208|where does the next line begin in an unfinished form|7|23|

### Does the zipper store holes? #2406

In #2406 the zipper has no holes. `GroutPlace.place` computes them, by the same rule for shapes, for the display and for the term.

|Keys|Layout|#2406|
|---|---|---|
|`12`, Left, Space|a hole, no space|a space|
|`(1↵··2` in the two ways of section 3|two programs|the same segment|
|`1 +` and three spaces|hole after the last space|hole after the first space|
|`1+`, Right|moves over the hole|does not move|
|`1+`, Shift-Right|selects the hole|does nothing|

*Where a hole is shown.* `HolePlacement.decide` puts it one space after the left token. If there is a space there, the hole is drawn in the column of that space, so nothing moves. If there is none, as in `1+`, the hole has no width and is drawn as a thin mark. The place does not depend on the caret. The caret does depend on the hole: it takes a shape that points toward it. The draft does not have a hole that follows the caret.

*What identifies a hole.* The id is computed from the enclosing place, the ids of the neighbors and the shape. A probe on the hole in `1+` stays on the hole when you type `2`. The `2` has a new id and no probe. After Backspace the hole and its probe are back. The other way fails: in `1+2` with a probe on `2`, Backspace loses the target, and typing `3` does not bring it back.

*A defect.* In `(1+`, a probe set at the hole lands on another piece. After `(1+`, probe, `2)` it is on `1+2`. The caret computes the id from the zipper, where `(` is unfinished. The display computes it from the completed copy, where the hole is inside the parentheses. The enclosing places differ, so the ids differ. I saw the same in `f(1+` and in our program at the key `+`.

The draft starts from an older state, before layout read members by lines and kept results by part. With 188 conflicts, I would take `GroutPlace` and `HolePlacement` from it and write the rest again on the base that you choose. I have not tried this.

### When is a form decided? #2888, #2137, #2695

**#2888** collects what has to happen after an edit in one function, `Settle.go`: join tokens, find separated delimiters, remold, place holes, and repeat while something changes. On layout, `Insert.go` and `Destruct.go` each call these steps themselves. It also stores the owed spaces in the hole and brings the test of typing orders. It does not change what `a|b` before `case` does. If you take the row, you have it.

**#2137** lets an earlier word become a delimiter when its sort changes:

|Keys|Layout|#2137|
|---|---|---|
|`a\|b=>c end`, Left ten times, `case `|the bar is a word|the bar is a rule|
|`a\|b`, Left three times, `case `|the bar is a word|the bar is a word|

The second fails because `Segment.reforge` runs only when a new complete tile encloses the bar. Without `end` there is none. The other direction, from delimiter to word when the `case` is deleted, is left out.

**#2695** changes the possible tokens. `1+-2` becomes a sum, and `1--2`, `1,-2` and `a::-b` read as one expects. It has a cost at `f@<-1`: `<` now ends the token, so a type application opens. The merge has no conflicts but does not compile: it removes `Token.is_potential_token`, which `Destruct.re` on layout still calls.

### What may be added to the copy? #2398

The completion of today adds delimiters. #2398 also adds what types require. With `f : (Int, String) -> Int`, the text `f(1` reads today as `f(1)`, which has a type error. The draft reads the program once, sees in `TypeObligations.derive` that a String is missing, and reads a second copy with a comma and a hole. The setting `reify_obligations` turns this on. I ran its tests of `TypeObligations`, which pass, but did not see its display. My trace covers only its delimiters, which are those of today.

### Where does the next line begin? #3208

Type `(`, Enter, `1`, Enter. Today the caret returns to column 0, and the `)` of the copy stands before it, after the `1`. In #3208 the line stays indented until you type `)`. This also changes meaning, by the rule on lines:

|Keys|Layout|#3208|
|---|---|---|
|`(↵1↵2`|reads `(1) ~ 2`|reads `(1 ~ 2)`|
|`let x =↵1↵`|the caret is at column 0|the caret stays indented; the line moves to column 0 at the `n` of `in`|

So this draft is not only about looks. It answers a part of the question on indentation in section 6.

## 6. Indentation

Indentation already has a meaning, but only in unfinished forms. It tells `CanonicalCompletion` where a missing delimiter goes. The function is `MemberLines.partition_segment` on layout and `CanonicalCompletion.partition_segment` on the row. A form that is not finished ends in one of these cases:

* There is a blank line. An open `{` is excepted.
* A line begins that is indented no deeper than the line on which the form began, and it does not continue the form. A line continues the form if it begins with a rule, an awaited delimiter or a token that needs an operand on its left.

|Keys|Read as|
|---|---|
|`(1↵2`|`(1) ~ 2`|
|`(1↵··2`|`(1 ~ 2)`|
|`let x = 1↵+ 2`|the `+ 2` belongs to the definition|
|`let a = 1↵let b = 2↵a + b`|`let a = 1 in let b = 2 in a + b`|
|`let x = (1↵2`|`let x = (1) in 2`|
|then `)`|`let x = (1 ~ 2) in ?`|

In the fourth row, indentation already does the work of `in`. The last two rows show its limit. The indentation proposes an end, and a later delimiter overrules it. A finished form does not look at indentation at all.

Inside `{ }` there is a second rule. The members of a module need no `;` on layout. `Insert.member_head_sort` asks whether a `let` begins a line at the indentation of the members. If so, it is a member and otherwise an expression with `in`. This decision is made when the `let` is typed and stored in the tile. The row does not have it. There, the second `let` of `{let x = 1↵let y = 2}` waits for `in`.

Four things in the present code are in the way of a notation in which indentation has a meaning.

**Format changes the program.** `Format(Pretty)` treats line breaks as free:

|Program|After Format(Pretty)|Reading before|Reading after|
|---|---|---|---|
|`(1↵2`|`( 1 ~ 2`|`(1) ~ 2`|`(1 ~ 2)`|
|`let x = 1↵x`|`let x =1 ~ x`|`let x = 1 in x`|the same, by the operator hole|
|`case x↵\| 1 => 2↵3`|`case↵x↵\| 1 => 2 ~ 3`|a `case`, then `3`|`case ? end`, then a second `case` on `x`|

The other commands, `Format(Preferred)`, spacing and indentation, left these three as they were. Cmd-S runs one of those by default. I found no test that compares the reading before and after `Format(Pretty)`.

**The editor indents by itself.** Enter inserts spaces, and `LocalReformat` moves lines when a form is finished. Where indentation decides the reading, these are edits of the program. In `let x = (1↵2)`, the `)` moves the second line to column 2.

**The place of a hole counts.** This is the case of `(1↵··2` from section 3.

**An ended form is not marked.** A `(` that ended at a line is stored like one that you have not finished. The editor shows the chip `)` in both cases.

## 7. Questions for you

They are ordered so that an answer helps with the next.

**1. Is a hole stored, or computed?** Program: `(1↵2`, Left, two spaces.

* *Stored, as now:* `(1) ~ 2`. Typed straight, the same text is `(1 ~ 2)`. You keep ids and selection of holes as they are. Every rule about spaces has to say on which side of the hole a space is, and saved text needs signs.
* *Computed, as in #2406:* one reading for one text. The hole in `1+` can no longer be selected alone, and there is no second position beside it. Everything in the table of section 4 must use the computed holes, and the ids must be the same in the zipper and in the copy.

**2. Where is a hole shown when the caret is elsewhere, and does it follow the caret?** Program: `(  )`, Left twice.

* *Fixed place, the caret points to it (#2406):* nothing moves when the caret does. Between the spaces, the hole is not always where you type.
* *It follows the caret within the gap, and returns to one space after the left token:* the hole is where the next key goes. The place depends on the caret, so moving the caret changes the drawing, and only the part that is drawn may depend on it, not the reading. In `1+` there is no space to draw it in. Then it has no width, or the text moves.

If the hole is another shape of the caret, the second choice needs a sign for holes away from the caret as well, since `f(, )` has two.

**3. What does a probe on a hole belong to?** Program: `let x = `, probe, `1 + 2`.

* *To the token that fills it, as now:* the probe shows `1`. With `(1 + 2)` it shows the sum. The id is handed over, so the hole must have an owner while you type and after you delete.
* *To the place:* the probe shows the whole definition in both. The place needs a name that survives a change of the neighbors. #2406 uses the ids of the neighbors, and the probe stays behind on a hole that is not there any more.

**4. May a later key change the form of an earlier token?** Program: `a|b`, Left three times, `case `.

* *No, as now:* the bar stays a word, and the text differs in meaning from the same text typed straight. Ids and probes on the bar stay.
* *Yes:* the bar becomes a rule. This is #2137, extended to the case without `end`. The way back, when `case` is deleted, has to be written, and a tile that a probe stands on can change its form.

**5. How much may the copy guess from an unfinished word?** Program: `let x = f 2`.

* *As now:* `let x = f in 2`. The body is seen at once, but a missing operator between `f` and `2` changes the whole program, and so does an `i` in `let x = 1 i 2`.
* *Only from what is typed and from lines:* `let x = f ~ 2 in ?`. The reading changes less from key to key. A `let` on one line has no body until `in` is there. The same rule about operator holes finds the missing `=` in `let x 1 in x`, which would then need other evidence.

**6. May types add to the copy?** Program: `f(1` with `f : (Int, String) -> Int`.

* *No, as now:* `f(1)` and a type error while you type.
* *Yes, #2398:* `f(1, ?)`. The types are computed twice, and the display has to tell your arguments from added ones. This has to be combined with the reading by parts on layout.

**7. Is a line break part of the program?** Program: `(1↵2`.

* *Only a proposal, as now:* a later `)` can take back the end. `Format` must still not change the proposal, which `Format(Pretty)` does.
* *Yes, for some forms:* `let x = 1↵x` is then finished and needs no chip. `Format` has to keep lines and indentation of those forms, automatic indentation has to be right in each case, and #3208 has to agree with it. Question 1 has to be answered first with "computed", or the hole has to be ignored when indentation is counted.

## Reference: all keys of the first program

The ids are those of one run, so they have gaps. The spaces of the copy are left out where they do not matter.

|Key|Zipper|What changes|Copy|
|---|---|---|---|
|`l`|`l¦`|tile 1, word `l`, Exp|`l`|
|`e`|`le¦`|tile 1 is `le`|`le`|
|`t`|`let¦?`|tile 1 is a `let` with shard 0; hole 2|`let ? = ? in ?`|
|space|`let ¦?`||the same|
|`x`|`let x¦`|tile 2, word `x`, Pat; hole 2 gone|`let x = ? in ?`|
|space|`let x ¦`||the same|
|`=`|`let x =¦?`|tile 1 has shards 0, 1 and the child `x`; hole 12|`let x = ? in ?`|
|space|`let x = ¦?`||the same|
|`(`|`let x = (¦?`|tile 12, `Parens` with shard 0; hole 15|`let x = (?) in ?`|
|`1`|`let x = (1¦`|tile 15; hole 15 gone|`let x = (1) in ?`|
|space|`let x = (1 ¦`||the same|
|`+`|`let x = (1 +¦?`|tile 20; hole 21|`let x = (1 + ?) in ?`|
|space|`let x = (1 + ¦?`||the same|
|`2`|`let x = (1 + 2¦`|tile 21; hole 21 gone|`let x = (1 + 2) in ?`|
|`)`|`let x = (1 + 2)¦`|tile 12 has shards 0, 1 and the child `1 + 2`|the same|
|space|`let x = (1 + 2) ¦`||the same|
|`i`|`let x = (1 + 2) i¦?`|tile 28, operator `i`; hole 29|the same|
|`n`|`let x = (1 + 2) in¦?`|tile 1 has all shards and two children; tile 28 gone|the same|
|space|`let x = (1 + 2) in ¦?`||the same|
|`x`|`let x = (1 + 2) in x¦`|tile 29, Exp; hole 29 gone|`let x = (1 + 2) in x`|
