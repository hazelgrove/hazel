# What #3447 adds to rich

These are V8 blocks, one fresh Node v24.22.3 process per row. Dev is
1914ec3d7c, also the merge base. Head is 424a6081a5. Names takes just
the two BuiltinsADT files from head onto dev, including KeyEvent and
MouseEvent alongside Html, Attr and their constructors.

| Build | read | makeTerm | cold/statics | cold/syntax | tydi/completion |
|---|---:|---:|---:|---:|---:|
| dev |334038|741444|180005|94755|324|
| dev again |334038|741444|180005|94755|324|
| head |333953|739938|189159|96346|341|
| names |332516|738069|190295|93930|317|

I built bench/hazel_bench.bc.js with dune's release profile on the
hazel-js-upgrade switch and used the rich invocation in
bench/perf_report.py measure_blocks (including count_work.js, --expose-gc
and --stack-size=8192). No skipped cases. The head adds 5.09% statics,
1.68% syntax and 17 completion blocks here. The quoted completion
endpoints 425 and 442 differ by 101 each from mine. Names alone more
than accounts for the statics increase in size, but even read moves.

## Hold the program IDs fixed

The seed in bench/scaling/count_work.js fixes the random tail of Id.mk.
It leaves the counter in src/util/Id.re running. Before the warmup read
(first takeWork), its low word was 3945 on dev, 4681 with names, 4689
on head. In scratch copies of the release JS I exposed the minter's
lo ref just before the function that increments it, and advanced lo[1]
to 4689 once at the first takeWork. No IDs were reused. Exposing the ref
without advancing it reproduced the original counts.

All these runs now give 333953 read, 739938 makeTerm, 96346 syntax
and 341 completion. Even unmodified dev code with just that counter
advanced gives the reported increases for syntax and completion.

| With head's program IDs | cold/statics |
|---|---:|
| dev |178246|
| head |189159|
| head bypassing one Exp wrapper call |189115|
| names |189115|
| names without KeyEvent and MouseEvent aliases |189083|
| names without the 89 new constructor entries |185844|
| names without Html and Attr and their constructors |178340|

I selected the omissions at startup in BuiltinsADT. I omitted the product
aliases from types, filtered constructor entries by Ctx.result_head_name_of
before adding types, or omitted the two sums from parameterized_aliases.
With everything enabled the probe reproduced 189115. The rows measure
separate omissions and need not add, since tree shape depends on insertions.

I kept per-function V8 range totals from the same takePreciseCoverage
calls. Head introduces a forwarding function in Exp.re called 44 times
by strip_wrappers. In a scratch bundle I called split_layers(false, e)
directly there, keeping the same wrapper cases. This removes exactly 44
blocks with all the renderer, livelit and JSON changes still present.
So the declarations account for 10869 of 10913 extra statics blocks at
fixed IDs. The ID shift offsets 1759 of those 10913 in the raw comparison.
