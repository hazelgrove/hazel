# How the editor reads keys

This page explains what the editor stores and what it reads as a program, so that you can decide three things: whether holes stay in the stored text, which of Andrew's six drafts to take up, and later whether indentation gets a meaning.

I ran every program here with the keys given, on layout (`a0210c16fc`) and on the printing row (`98e73c6581`). Neither contains the other. Unless the text says otherwise, both behave the same. Function names are those of layout. The reference with more detail is `docs/tylr-page.md`.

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
2. There is an operator hole. A missing delimiter can take its place, because it has the same shape.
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

`i` alone is a variable elsewhere. Here it stands after a finished operand, and it is the beginning of `in`, for which `let` waits. The editor stores it as an operator, so that `(1 + 2)` does not get an operator hole beside it. The copy already reads it as `in`. This is evidence 1 of the list.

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

