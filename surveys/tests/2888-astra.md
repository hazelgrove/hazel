# #2888 · What a passing run can miss

## For the maintainer

* **Replacing part of a let can change the meaning without failing the one-edit law.** In `let x = 1 in x`, select `1` and paste `2`. Just having `=` or `in` in the result switches off comparison with a fresh reading. Check every complete replacement first. Excuse only the actual difference at a competing delimiter.
* **One disputed token can hide a second error anywhere.** Put `case ` before `a | b => c end`. A displaced rule suffices for the entire entry. No retyping follows. Changing a bracket uses a different escape hatch on the first disagreement. Neither test checks the rest of the expression once excused.
* **An entire class of random walks is out of scope.** Even a single colon removes the walk. A newline anywhere and an open round or square bracket anywhere also suffice. A fixed seed alone no longer explains the result.

These are readings of acfe89069864 against origin/dev 74c6167871. Measurements and experiments follow in subsequent commits. There is no test/Test_ReadBack.re on either ref. I will count the corresponding unfinished paths where they run.

## The claim

For the same finished text every route should produce the same tokens with the same forms, sorts, holes and meaning, and at every unfinished step the pieces should fit their context.

That needs a check of the text of the edit itself, a structural comparison with a fresh reading, an independent check on meaning and a further edit that uses the saved caret, probe and spaces. A fresh left-to-right entry can expose dependence on history. Making the term twice with the same machinery cannot expose a shared reading error. In the compact paste law Menhir's result is used for admission only.
