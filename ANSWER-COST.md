# What the new rule costs (Reassociate.finish, Segment.read_tokens)

This is about how it is narrowed now; `14be59b671` did more, see the table.

1. **When.** Only when a key adds, removes or changes a delimiter that a form can
   own (`let`, `=`, `in`, `(`, `|`, …). That is asked of the tokens beside the
   caret, in the next word on either side (Reassociate.changes_delimiters). A
   paste or a cut of more than a key always counts as such.
   The tokens of a level are read again (Segment.read_tokens) when what changed is
   more than an operand, so also for an operator: a `:` changes what a word opens.
2. **How much.** Tokens and forms, never the term. First the item around the
   edit: the definition, or the module member. If that is left unfinished, the
   levels around it are looked at once, not into the forms there, for the
   delimiters that it lacks. Only if all of them are there is the whole program
   read.
3. **Counts.** Pieces looked at for one key in the middle of a program of 900
   lines (one definition each, about 9,000 tiles). In brackets: the same with an
   unfinished `(` in the last line.

| key | before the rule (`4e180549fa`) | as pushed (`14be59b671`) | now |
|---|---|---|---|
| a letter in a name | 0 (0) | 9,002 (18,005) | 0 (0) |
| a digit | 0 (0) | 9,004 (18,007) | 0 (0) |
| an operator | 0 (0) | 9,006 (18,010) | 4 (4) |
| a delimiter typed that finishes the item | 0 (0) | 9,007 (18,010) | 16 (16) |
| a delimiter typed that leaves it unfinished | 6 (6) | 18,014 (18,016) | 926 (927) |
| a delimiter deleted | 6 (6) | 18,014 (18,016) | 929 (930) |

The counter is Segment.pieces_searched. It does not count what settling did
before the rule as well, such as remolding. In processor time a whole key took 40
to 100 ms in all three, and the differences are within what one run varies from
the next on this shared machine.

`Test_PerfBudgets`, "A key in the middle of 900 lines", holds these as budgets.
