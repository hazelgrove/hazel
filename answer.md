Worth a focused trial. A survivor means the selected tests tolerated that
change. It cannot identify every unwatched line.

On origin/dev cf00c94ecb, mutaml 0.4 instrumented Coverage.re through
Hazel's existing Reason and dune PPX pipeline. With seed 42, rate 100%
and GADT mode on, it produced 51 mutations. The js_of_ocaml test build
succeeded and all 147 quick Pattern Coverage tests passed with no mutation
selected. I used a filename guard in the vendored PPX and added it to
src/language/dune in a temporary clone. Native tests were not tried.

The two quick suites (Pattern Coverage Checker and Laws, QCheck seed 42)
failed on 41/51 (80.4%). Two more hit the 20 s wall limit. At lines 536
and 543 the search retries the same occupied number forever. Eight passed.
Median CPU was 2.752 s, mean 3.480 s including timeouts. Two unmutated
controls cost 2.589 and 2.678 s. Four workers, one fresh Node process
per change. CPU includes child user and system time.

Disabling the GADT restriction generated 89 changes. I matched spans and
replacement text against the first manifest and ran just the 38 additions.
26 failed and 12 passed. Across distinct changes, 67/89 (75.3%) failed,
two hung (77.5% detected including hangs), and 20 passed. Median CPU was
2.647 s and mean 3.043 s including hangs. These are fresh-process costs,
not Alcotest elapsed times. No other suites were used to score changes.
