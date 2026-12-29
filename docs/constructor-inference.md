# Type arguments of constructors

The solver treats a constructor use like a function use. The expected
sum can also say which declaration owns the constructor. See
[how the arguments are found](type-inference.md) and the executable
examples in [Test_Inference.re](../test/Test_Inference.re). The tests
start with the written program, remove its type applications and compare
the types, marks, elaboration and result.

## Supplying the arguments

| Use | Written | Result type |
| --- | --- | --- |
| `Some(3)` | `Some@<Int>(3)` | `Option(Int)` |
| `[None,Some(3)]` | `[None@<Int>,Some@<Int>(3)]` | `[Option(Int)]` |
| `Some(?)` | `Some@<?>(?)` | `Option(?)` |
| `[None,?,Some(3)]` | `[None@<Int>,?,Some@<Int>(3)]` | `[Option(Int)]` |

For `type Choice(a,b) = + Left(a) + Right(b)`, `Left(1)` supplies
only the first argument. It runs as `Left@<Int,?>(1)`. In
`[Left(1),Right(true)]` each constructor supplies the other's missing
argument. Reversing the elements keeps both at `Choice(Int,Bool)`.

A constructor may have the same payload at every type argument.

```hazel
type Ghost(a) = + Tag(Int) in
let x : Ghost(Bool) = Tag(1) in [Tag(2),x]
```

The annotation supplies `Bool` to the first `Tag`. The name in the type
of `x` supplies it to the second. Both constructors are `Tag@<Bool>`.

## Choosing a declaration

```hazel
type First(a) = + Shared(a) + One in
type Second(a) = + Shared(a) + Two in
let x : First(Int) = Shared(1) in x
```

With no expected sum, `Shared(1)` would use the second declaration.
The annotation picks the first in both `Shared(1)` and
`Shared@<Int>(1)`. A checked path works too.

```hazel
module M = { type T(a) = + Pack(a) } in
let x : M.T(Int) = Pack(3) in x
```

Here `M.T(Int)` identifies the family that provides `Pack@<Int>`.

## Keeping a polymorphic constructor

A bare definition of `None` keeps `poly a -> Option(a)`. When matched,
it is used at an instance. In
`let n = None in case n | None => 0 | Some(x) => x end`, the other
branch gives `Int` for the payload. The result is `0`.

An annotation of `?` can carry a polymorphic value. In
`let f : ? = Some in f@<Int>(3)`, the type application runs and the
result is `Some(3)`.
