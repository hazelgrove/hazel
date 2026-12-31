# Stepping with filters

A filter chooses which steps the stepper offers in its body. It has no effect on the result of ordinary evaluation.

```hazel
debug eval($e) in
debug stop($v + $v) in
(1 + 2) * (3 + 4)
```

The outer filter runs everything silently. The inner one shows additions whose operands are values. You can choose either addition first. After the other addition, the multiplication runs automatically and the result is 21.

## Writing a filter

Write `debug action(pattern) in body`. Only `debug` opens a filter. The action names can be ordinary variables elsewhere. Write the action directly after `debug`, without parentheses around the whole condition. You can fold the call or its head without changing which steps are shown.

| Action | When an expression matches | After the expression changes |
| --- | --- | --- |
| `stop(p)` | Offer the step | Match again |
| `hide(p)` | Take the step automatically | Match again |
| `step(p)` | Offer the step | Keep showing steps until this expression finishes |
| `eval(p)` | Take the step automatically | Keep running until this expression finishes |

For a program written with the older four keywords, change `pause p in`, `hide p in`, `debug p in` and `eval p in` to `debug stop(p) in`, `debug hide(p) in`, `debug step(p) in` and `debug eval(p) in` respectively. Replace any `?` intended to match everything with `$e`. You can now use `pause`, `hide` and `eval` as variable names. The keyword `debug` stays reserved. Rename any variables called `$e` or `$v` before migrating. These names now stand for wildcards and cannot refer to a binding.

Patterns use expression syntax. The two wildcards are independent at each occurrence.

- `$e` matches any expression, including one that still has steps.
- `$v` matches a value. It accepts `Some(3)` and a finished module. It rejects `Some(1 + 2)`, a variable, a hole and a list with a hole such as `[?]`.
- `?` remains a hole. For example, `debug hide(?) in 1 + 2` still offers the addition.
- A name in a pattern refers to its binding where the filter is written. Matching respects renaming of bound variables and looks through presentation wrappers such as parentheses and ascriptions.

## Choosing what to see

```hazel
debug eval($e) in
let fac : Int -> Int =
  fun n -> if n < 2 then 1 else n * fac(n - 1)
in
debug stop(fac($v)) in fac(3)
```

This stops at the calls on 3, 2 and 1 and returns 6. Change the outer filter to `debug step($e)` and the inner one to `debug eval(fac(2))`. Taking the subtraction `3 - 1` now leads straight to `3 * 2`. With `debug hide(fac(2))` instead, the call step is automatic but the body of the call is visible, starting with `2 < 2`.

A filter applies inside its body, including calls made there. A match around a subexpression also affects steps inside that subexpression. The innermost applicable filter wins. With no applicable filter, steps are visible subject to the stepper settings. A filter cannot reveal a step hidden by those settings. When the stepper offers several choices, it can include a later step that the evaluator would take only after another. Such an early step is never taken automatically.

Matching depends on the form of the program at the current step. With `debug eval($e)` outside, `debug stop(M.f($v)) in M.f(2)` can stop on the projection. After projection the call contains the function itself, so the same pattern can miss the call. Explicit type applications such as `id@<Int>($v)` have the same limitation.

## How it works

Both parsers recognize the action in the condition. Statics checks the whole condition for editor information, then stores the elaborated pattern and the action with its own source identity. An unfinished condition can remain unresolved. The body is checked either way.

`EvaluatorStep` uses the transition rules in substitution mode to find candidate steps and to take one. For each candidate the stepper walks the path from the root to that step. `FilterMatcher` compares patterns using the environments of the filter and the candidate. The stepper remembers a persistent match by wrapping the matching expression in a *residue* carrying the action and the number of intervening filters. If an early binding moves the expression, a filter that moves with it still has priority over filters at the destination. This lets a more local action decide the current step without losing an enclosing persistent match. The wrapper is internal and disappears automatically on completion.

A saved step records its expression and occurrence number. `ProofHacks` counts matching occurrences in preorder, including nested ones. It distinguishes the filter wrapper from its contents so the stepper can find the intended expression again when IDs change.
