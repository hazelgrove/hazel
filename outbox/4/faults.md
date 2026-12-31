Search is by binding or member name. The prelude has no editor tile to jump to. Exercise mode supplies a separate context of requested declarations and still uses the standalone list.

Folds belong to the displayed type object and binding. An edit that rebuilds an equal type also clears its choices. A new editor clears the choices and the search. The comparison has the same display depth limit for highly shared types as the printer, as described in [the panel notes](../3/faults.md).

I measured `d1e28478a83986cb6a0691035b27f25b13b9860f` before bringing in the updated modules branch and the later drawer, naming and projector fixes. The comparison with the merge base of dev spans 1,243 commits. It reported higher counts on 31 of 59 stages and more evaluator steps on two reference programs with fewer static errors. The older revision needed its own incremental harness.

I repeated the stage counts and those two programs against the exact starting commit, `e5fd2a6c9db71881dcf05d96e853ecbb96a2a480`. The evaluator steps matched for both programs. Of the 59 V8 block counts, 52 matched exactly. Six stages added three block executions each. These were evaluation and re-evaluation for let100 and let500, and both modes of eval-bench. The statics count for `type-name/alone/n` fell from 1,230,610 to 1,230,344. I did not isolate the cause of those small differences.
