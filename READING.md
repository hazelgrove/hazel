# A reading of "the list, option and pair functions have types" (ff74b28322..f9cd624752)

Work in progress: this file is pushed as the reading goes on. "Before" is ff74b28322,
"now" is f9cd624752. Every program was run on both, unless it says otherwise.
A name with `u` (`umap`, `ulen`) is a function written in the program with the same type as
the builtin: where it fails before this step too, the cause lies in the steps below.

## Faults (reproduced)

### 1. A builtin given to a function without annotations is accepted, and the program is stuck

    let apply = fun f -> f([1, 2]) in apply(length)

Before: `2`. Now: no error, and the value is the stuck `(typfun a -> fix length -> ...)([1, 2])`.
The same with `let apply = fun (f, xs) -> f(xs) in apply(head, [1, 2])` and
`let f : ? = reverse in f([1, 2])`.

### 2. A partial application whose type nothing says is an error

    let first3 = take(_, 3) in first3([1, 2, 3, 4])

Before: `[1, 2, 3]`. Now: "Type argument a is not determined by this use".
This step also changes it for the user's own functions (`uinit(_, 3)`): `Inference.fits` drops a `_`.

### 3. A builtin as an argument, over a list whose element type is `?`

    let sizes = fun xss -> map(xss, length) in sizes([[1], []])

Before: `[1, 0]`. Now: an error at `length`.

### 4. Pairs with labels are refused by `assoc`, `unzip` and their family

    let table = [(key="a", value=1)] in assoc(table, "a")

Before: `1`. Now: "Type argument b is not determined by this use".

### 5. A shipped slide has an error more than it is meant to have

`hazel-programs/docs/b2t2/errors-using-tables-brownjellybeans.hz`: 1 before, 2 now.

### 6. Walks double with each nested callback that has a `let` in it

`map([(a=1)], fun x0 -> let y0 = map([x0], fun x1 -> ...) in y0)`: 12 deep, 13 walks before, 16382 now.
