(a) The paragraph that begins "If a variable's name means something else at that place, it has a prime":

If the name of a variable that the type binds itself means something else at that place, it has a prime, as `a'`. A variable that a definition around the type binds stands for one place in the program. It is shown as `a`, or with a tag, as `a~9f1`, if the name means something else there. In both cases it is a link to where its name is written, and it never has a prime. In one type, two different variables never look alike. Each type is read by itself: a variable that nothing binds is quantified at the colon, so `a -> a` may stand beside `a -> Int`.

(b) The first row of its table:

| `id(1)`, with `id : a -> a` | Expecting type `? -> ?` but got inconsistent type `poly a -> a -> a`; apply it to type arguments, e.g. `id@<Int>` | `id` has type `a -> a`; it needs a type argument, e.g. `id@<Int>` |

(c) The row "two different variables `a`, both out of scope":

| two different variables `a`, both out of scope | Expecting type `a'` but got inconsistent type `a'` | Expecting type `a~461` but got inconsistent type `a~4c1` |
