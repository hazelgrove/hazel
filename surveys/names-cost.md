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
