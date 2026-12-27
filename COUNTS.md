# Work of Statics.ImplicitQuantification 76

With 1,024 leaves and 40 then 80 binders, 521d5539ce took 5,318,063 then 12,926,302 blocks. With #3643, ac13c2508c took 5,522,782 then 13,661,143. Work rose by 3.8% and 5.7%. Doubling the variables multiplied work by 2.43 and 2.47 respectively. This includes work on the binders themselves.

I built each revision in the dev profile with a standalone test/perf_budgets.re entry point. Each fresh node process preloaded bench/scaling/count_work.js and test/idb_stub.js. I called EditorWork.take_work immediately before and after statics_unchecked on AtOnce.exp of the test text, changing only k. All four maps had zero errors.
