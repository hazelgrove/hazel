# A trial: a warning for two names of one type

**Recommendation: only a note in the cursor inspector, no warning.** In
everything we ship and in the module tests the warning never fires, so there is
no evidence that it helps, nor that it annoys. Of the five mistakes in ten
programs written for it, it catches three; it misses the one in an argument and
the one in a sum.

| Programs | Distinct | Places (1) | with names (2) | Warnings |
|:--|--:|--:|--:|--:|
| Documentation slides (5 derivations among them) | 79 | 165 | 9 | 0 |
| Tutorials, code and solution | 105 | 177 | 3 | 0 |
| Exercises (4), with solutions and buggy versions | 11 | 2 | 0 | 0 |
| `bench` corpus, beyond the slides | 2 | 1 | 1 | 0 |
| `Test_ModuleDesign`, mostly generated | 15,814 | 887 | 4 | 0 |
| `Test_Statics_Modules` | 563 | 10 | 1 | 0 |
| `Test_Evaluator_Modules` | 1,347 | 9 | 0 | 0 |
| `Test_LivelitsList` | 73 | 542 | 170 | 0 |

(1) An `if`, a `case` or a list of two or more, where nothing says which type is
expected. (2) Those where two or more of the branches or elements have a type
with a name.

The programs and scripts are in `trial/`.
