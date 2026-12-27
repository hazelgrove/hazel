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

## Ten survivors with observable differences

I inserted trial/probes.re.txt at the start of the list inside List.concat
in Test_CoverageLaws.tests in the disposable clone. Case 0 passed twice
without a mutation and failed separately for every ID below in the
89-change build. Numbers in the first column refer to Coverage.re.
These are observable through exported functions. Several are helper
contracts and may have no effect on a user's program.

| Line | ID | Change | What distinguished it |
|---|---|---|---|
| 31 | 0 | Truth becomes refutable | is_irrefutable must accept Truth |
| 44 | 2 | Hole cannot miss | Check the three Boolean pairs below |
| 219 | 19 | Unknown counts as fully enumerated | An empty set cannot enumerate unknown constructors |
| 350 | 25 | Empty witness list reports nonempty | Check is_empty before adding a wildcard |
| 351 | 26 | Nonempty list reports empty | Check again after adding a wildcard |
| 427 | 34 | SInt uses the Float decoder | A key for signed 3 belongs to SInt |
| 429 | 32 | Nat uses the String decoder | A key for natural 3 belongs to Nat |
| 561 | 49 | Arrow reaches the normalization error | cons_from_type must produce a wildcard for Int to Int |
| 608 | 57 | Product default loses its fields | Two Boolean wildcards must remain a pair |
| 640 | 60 | Zero entries become an empty tuple | to_pat on empty must give a wildcard |

The strongest example uses (true, hole), (hole, true), (true, true).
No row is redundant since either hole may miss. The same probe also
caught lines 798 and 1244 when the checker forgot which rows might miss.
Test_CoverageLaws.re already has an independent matcher, but gen_pat
doesn't draw these holes and matches treats them like wildcards. A
redundancy law needs possible misses as well. The other direct checks
exercise APIs that a final exhaustiveness verdict alone cannot test.
I left out equivalent branch merges such as lines 219–220 (both false)
and the overwritten initial flag at 669. No permanent test or product
change was made. Added quick-suite cost is zero.

## Reproduction

In a clean disposable clone with npm ci, use opam source with switch
hazel-js-upgrade to put mutaml.0.4, stdlib-random.1.2.0 and
ppx_deriving_yojson.3.10.0 in separate directories under vendortrial.
No switch installs. Append (vendored_dirs vendortrial) to root dune.
Wrap the body of impl_mapper in mutaml/src/ppx/entry.ml as follows.

```ocaml
if Filename.basename (Ppxlib.Expansion_context.Base.input_name ctx)
   <> "Coverage.re" then ast else begin
  (* existing body through mapper_obj#transform_impl_file ctx ast *)
end
```

Append `mutaml -- -seed 42 -mut-rate 100` after ppx_deriving.eq in
src/language/dune. For the second run add `-gadt false` after 100.
This preserves ppx_fuse_fun and the existing derivers. Dune rejected
:standard as a module name in per_module. Build @check then
test/haz3ltest.bc.js and test/idb_stub.js. I used --sandbox=none.
Coverage.muts was missing after the build. From _build/default replay
the compiled PPX driver containing MUTAML_MUTANT with the same flags.
For example, for the first build use

```sh
p=src/language/statics/Coverage
driver=$(rg -l --no-ignore -a MUTAML_MUTANT .ppx -g ppx.exe)
"$driver" -seed 42 -mut-rate 100 -loc-filename "$p.re" \
  -impl "$p.re.ml" -dump-ast -o "$TMPDIR/replay.ml"
cp "$p.muts" "$TMPDIR/Coverage.muts"
```

Use one driver from the matching build. The replay is for metadata only.
From the clone root run trial/run.py with Python 3, the manifest path
and a new output directory inside one four-worker Steve allocation.
It reuses test/run_node.sh for the actual invocation. The driver adds
per-process CPU accounting, deadlines and per-ID logs. Check the controls,
test counts and failure summaries before classifying exits. IDs in
first.txt and additional.txt are local to their respective builds.

## Nightly use

1. Diff the merge base against the PR head with git diff -U0 --find-renames.
   Collect added line intervals on the new side, skipping deleted lines.
2. Build the changed modules once with a full-path PPX allowlist and
   pin flags. Save the manifest as a declared output or replay as above.
   Select only IDs whose entire edit lies on changed lines. Respect
   exclusive end offsets. Skip mixed multiline spans and list them
   separately for review. Use source offsets since replacement text is OCaml.
3. Require a passing unmutated control for the selected quick suites.
   Run fresh processes with one ID each, no inner sharding, bounded by
   memory and cores. Record hangs separately. Recheck survivors against
   broader tests before reporting gaps. Review equivalent changes manually.

At 89 mutations per 1,259 lines, 300 comparable changed lines suggest about
21 mutants or 64 CPU seconds. With enough RAM for 21 Node processes,
32 cores fit one wave. Allow roughly 3 s for a control and 3–20 s for
the wave, plus one build. A 30 s build would give 36–53 s total.
This is a planning example, not a 32-core measurement. Dense edits,
multiline overlap and other suites can change the cost. Broader retests
are extra. No nightly job was installed.

After restoring the disposable checkout, @check, make fmt, make ci-check,
make ci-test-quick and make ci-test-perf passed. The four quick shards
reported 9,478 tests with 19 skipped. The complete quick run was a clean
baseline only. Survival against unrelated suites is unknown.
