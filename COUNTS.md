# Recursive type entries in #3676

The tables count statics blocks in `bench/scaling`. Each dot offers the
fields of its operand. The first checker below opens the same recursive
type for each field at every dot. The second shares the heads within the
type scope. Both have the normalization fix.

| Entries | Circle before | Circle shared | Growing argument before | Growing argument shared |
| ---: | ---: | ---: | ---: | ---: |
| 2 | 146,669 | 106,694 | 519,833 | 424,849 |
| 4 | 526,824 | 283,445 | 1,991,903 | 1,323,579 |
| 8 | 2,562,129 | 926,410 | 10,060,013 | 4,850,517 |
| 16 | 17,411,242 | 3,727,286 | 71,270,039 | 21,709,326 |
| 32 | 144,510,910 | 17,037,762 | 640,751,483 | 110,212,568 |
| Fitted power of n | 3.10 | 2.25 | 3.22 | 2.39 |

These are the same two families before the merges, with the checker at
`0775276712` and `3331f9058d` respectively. In the first, each entry names
the next and the last names the first. In the second, each step adds a
list around the parameter and the last field puts the first under a list.
Every field is used. Both tests have a limit of n^2.45.

## After merging dev and #3687

Each column gives the number of blocks at that size n. A dash means the
family uses a different range. The fitted powers describe the measured
range. The mutual family has n² references in its source.

| Family | 1 | 2 | 4 | 8 | 16 | 32 | 64 | Fit |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| circle of entries | – | 107,235 | 284,356 | 928,061 | 3,730,417 | 17,043,909 | – | n^2.25 |
| circle with growing arguments | – | 434,222 | 1,362,001 | 5,026,297 | 22,618,220 | 115,549,466 | – | n^2.40 |
| mutual entries | 109,695 | 245,473 | 851,700 | 4,740,515 | 48,116,147 | – | – | n^3.48 |
| doubled entries | – | – | 395,517 | 918,905 | 2,862,200 | 10,948,872 | 45,427,545 | n^2.09 |
| doubled entries, of a hole | – | – | 399,559 | 926,640 | 2,884,710 | 11,027,242 | 45,719,035 | n^2.09 |
| doubled entries, of a variable | – | – | 390,058 | 908,273 | 2,846,466 | 10,927,578 | 45,445,633 | n^2.09 |
| nested mistakes | – | 187,077 | 559,779 | 2,122,998 | 10,214,918 | 67,303,507 | – | n^2.82 |

## First round

The first round compared `290c58fb20` with the first version of the
shared entry checker. The scaling check stops early when a doubling
exceeds its growth cutoff.

| Family | Before | First round |
|---|---|---|
| doubled entries, closed, n = 4 / 64 | 440,495 / 191,288,278 (n^2.69) | 489,719 / 65,684,536 (n^2.09) |
| of a hole, n = 4 / 8 | 1,199,587 / 28,213,187 (stopped) | 494,776 / 1,242,107, then at n = 64, 66,129,321 (n^2.09) |
| of a variable, n = 4 / 8 | 1,322,263 / 30,982,471 (stopped) | 487,079 / 1,225,672, then at n = 64, 65,786,983 (n^2.09) |
| all entries refer to all, n = 2 / 4 | 370,630 / 6,279,994 (stopped) | 286,747 / 1,204,086, then at n = 16, 106,885,463 (n^3.69) |
| a mistake at each level, n = 4 / 8 | 786,199 / 11,241,566 (stopped) | 603,121 / 2,364,558, then at n = 32, 73,342,181 (n^2.77) |

## Comparison with dev

The comparison with `1914ec3d7c` found the same evaluator step counts on
all 74 comparable cold runs (3,530,903 steps). On 109 edits both versions
took 3,588,270 steps from scratch and 2,748,598 incrementally. They reused
13,520 nodes each.

Seven stage counts rose. Only `rich/cold/statics` crossed the report's
advisory threshold.

| Stage | dev | After both merges |
| --- | ---: | ---: |
| rich/cold/statics | 180,005 | 183,530 |
| let100/cold/statics | 344,307 | 344,607 |
| let100/edit/statics | 4,043,573 | 4,043,873 |
| let500/cold/statics | 1,906,317 | 1,907,817 |
| let500/edit/statics | 20,804,810 | 20,806,310 |
| eval-bench/plain | 59,461,456 | 59,483,843 |
| eval-bench/incr | 60,029,264 | 60,051,639 |

For `rich/cold/statics`, dev with #3687 alone counted 180,123. Adding the
first round of #3676 counted 183,407. The current checker with a separate
cache for each kind query also counted 183,407. Looking up the type scope
to share that work adds 123 blocks here. This example uses a module and
type annotations but has no circle to share.
