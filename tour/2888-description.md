🤖 **The law:** the same text is the same program, however it was typed, pasted, edited or loaded. Precisely: the forms and sorts of the tokens, the holes and the term depend only on the text. It is claimed for finished programs. While a program is unfinished, its tokens and holes still fit the forms that are there. `Test_TypingOrder` checks this on random programs made from Hazel's own list of forms.

For example, `1 : Int - 2` used to give `?` and three errors. It now gives `-1` with no errors.

**Where it does not hold:**

- Parts typed out of order: `case a` in front of `| b => c end`, `hint` in front of `1 test 2 end`, `{` in front of `type t = a in 1}`, `typ` in front of `fun t -> 1`, `!()` in front of `*`, `of_ctx valid a * 1` in front of `end end`.
- Symbols that touch: `let x=-1 in x` has two errors typed, and is `-1` in a file. A paste puts a space there.
- A definition with its `in` in a module, `{let x = 1 in x}`: two errors typed, none in a file. This and the line above are as on `dev`.
- Two forms that would cross: ` (` typed after `then` in `(test (if 1 then) else a) end)` takes the `end` from the `test`.
- A wrong bracket: `]` changed to `}` in `let x : [a] = 1 in x`. Changed back, the program is whole again.
- One of two equal delimiters deleted: the first `end` of `test test a end end`.
- Probes: in a file, `-^^probe(1 + 2)` is still read as `-1 + 2`. `let x = ^^probe(a)in x` without the space gives the name `ain`. A line commented out and in again loses its probe.

**One step after every edit.** Start with `Settle.around_caret`. An edit can take a delimiter away from its form, or leave a hole, a probe or the selection behind. `Settle.go` puts this right, with `Zipper.settle` at its core, and every edit goes through it. Formatting and indenting only move spaces.

**Delete** now leaves the caret next to the word, as Backspace does: `let` with its `t` deleted and typed again is `let`.

**Loading and pasting** read an annotation in brackets or in a projector as typing does: `(1 : A + B)` is an addition. This costs about 0.1 % more calls when a file is loaded.

**Probes:** a typed or pasted probe does not change what a program computes, apart from that `ain`, and `f ^^probe(1 + 2)`, which is not a call, as on `dev`. `^^probe` typed in `-(1 + 2)` keeps the parentheses.

**Work, in counted calls against `dev`:** an edit in 500 definitions 19 to 27 % less, reading a program 4 to 8 % less, making the term 3 % more, pasting 10 to 11 % more, as a paste is now checked to mean what typing it would mean.

---
Part of the #2431 split · tracker: https://claude.ai/artifact/LCrJ3qNs1quzdPDoTK96B4 · stands on #3551

Fixes #3640.

🤖 Generated with [Claude Code](https://claude.com/claude-code)
