# The stepper needs two clicks for one step

Program: `let a = 1 in let b = 2 in a + b`, in Scratch, stepper on, proofs off
(the default). Headless Chromium, 1400x900, real mouse events through the
DevTools protocol, dev-profile builds of d166baa8fa (head) and 5ec9038b9e
(origin/dev; its label says "dirty" because of copied `bench/` files only).

## What happens, on both builds alike

| state | program shown by the stepper | picture |
|---|---|---|
| before | `let a = 1 in let b = 2 in a + b` | stepper/{head,dev}-1-before.png |
| after click 1 on the green `let` | unchanged, the expression is selected | -2-after-click-1.png |
| after click 2 | `let b = 2 in 1 + b` | -3-after-click-2.png |
| after click 3, on the next green `let` | unchanged, selected again | -4-after-click-3.png |

So every step costs two clicks, not only the first.

## Since which commit

9b184f2e9e, "double click to step" (Matt Keenan, 2025-09-12). It reached dev
with #1835, "Theorems at the bottom" (merge 346c8f414d, 2025-11-25). Before it,
the green region called `signal(TakeStep(x))` on the first mouse down. This is
read from the code; I did not build a version that old.

## Is it meant?

The mechanism is meant, its effect outside proofs is not wanted. Selecting an
expression is what proof mode acts on. Issue #2043, opened on 2025-11-25 by the
same author, is still open: "Don't require double click on stepper when not in
proof mode". A triage note of 2026-12-11 there names the same code. I found no
test of the click and no code comment about it.

## Cause

`src/web/app/editors/result/StepperEditor.re`, `View.deco`, `next_steps`
(about line 89): on mouse down it steps only if the step's id is already
`selected_id`; otherwise it selects the expression. It does not look at whether
proofs are on.

## Smallest repair (not made)

Give `deco` the value of `globals.settings.core.evaluation.enable_proof` (from
`View.view`), and take the step at once when it is off:

    !enable_proof || Some(List.nth_exn(model.next_steps, x)) == selected_id
      ? signal(TakeStep(x)) : inject(Select(PointToPoint(range)))

`refl_steps` needs no change: it is filled only when proofs are on. Theorem
cells set `enable_proof` themselves, so they would keep two clicks.
