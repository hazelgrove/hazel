# Hazel in Chromium

Trial `ffe69e2878` and dev `d0d18e151d` share base `506d903641`.
The dev tip already contains #3182, #3418, #3220, #3101 and #3503.
I count images opened for visual inspection, including crops, separately from screenshots saved as evidence.

## New against dev

| Fault | Steps from a fresh page | Observed and expected | Comparison and PR | Screenshot |
|---|---|---|---|---|

## Also on dev

| Fault | Steps from a fresh page | Observed and expected | Comparison and PR | Screenshot |
|---|---|---|---|---|

## Session log

- 22:49 UTC. Started the release build and set up localhost on port 21032. No images inspected. Browser checks pending.
- 22:56 UTC. In Chromium 159 at 1360 × 850 I typed a binding and arithmetic, pasted a [gradebook](qa/ready/grades.hz), followed syntax errors from Problems and corrected the calls. The result was (80, 5, 16). I tried One, Many, All, a pin on 19, unpin, F12 and type probes. Editing 19 to 18 gave (79, 5, 15).
- In the [orchard](qa/ready/orchard.hz), replacing 3 with true showed expected Int and self Bool. I checked every text state through 33 undos and 33 redos of a sum in the constructor, then folded the case in size, reloaded, and unfolded it. The text matched and the result was (first = 45, total = 63). No images inspected.
