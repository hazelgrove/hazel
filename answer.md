Worth a focused trial. A survivor means the selected tests tolerated that
change. It cannot identify every unwatched line.

On origin/dev cf00c94ecb, mutaml 0.4 instrumented Coverage.re through
Hazel's existing Reason and dune PPX pipeline. With seed 42, rate 100%
and GADT mode on, it produced 51 mutations. The js_of_ocaml test build
succeeded and all 147 quick Pattern Coverage tests passed with no mutation
selected. I used a filename guard in the vendored PPX and added it to
src/language/dune in a temporary clone. Native tests were not tried.
