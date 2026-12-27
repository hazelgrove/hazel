# Five module steps, 27 December

The five merges start on c3cd5b5c6b. Each has the prior tip of its own step as first parent. The review and test repairs follow the merges. Each reviewed tip contains the preceding reviewed tip. Step 5 descends from f3b6806d21. The later modules at cbbb62736a are untouched.

| Step | Merge | Reviewed tip | Conflict files at first merge | Quick passed |
| --- | --- | --- | --- | ---: |
| Visible modules | 35e6530b27b7e17dc473c9c0c60cfa69732adede | 7aeb2d266d0ddec751b0f4ea38e4a604c6ddbadd | 7 | 11435 |
| Written signature | 3294b434fc1420cada0558a0bf5d208e0abded97 | da6154bc7483c3d7ee1a269fa332b162f13674b6 | 0 | 11518 |
| Names | 4d43c0ee325cf2d9452d1d668706d3d6ce260d44 | 274f631b4de402f3b64dfe9ffef5419326f4df05 | 1 | 11739 |
| Second names | 294864bf0bdad5b200d74eb565e0c563072819ee | 186e20047c7e6163792850913daf756aac75bd0d | 1 | 11795 |
| Names that meet | 3db173f0889b5dc3ac2772d0611a6f58778b89e6 | b9fa009c4f623ef3d1b1c01f2a9a9938aa1a9324 | 0 | 11834 |

All reviewed tips passed formatting, dune build @check, make ci-check and two quick shards. Steps 1 and 5 passed 32 budgets and 37 and 39 scaling families respectively. For 75 programs evaluator steps went from 3,531,806 to 3,530,721 and 3,530,706. Across four editor actions the increases were 155,844 and 202,954 calls. Most came from edits of the 500-binding example. Pasting 64 numbers took 313,173 and 312,946 calls under the 323,000 budget after the printer reused its complete-data check.

A module binding keeps the marks and casts of the expanded let. Signature traversal visits holes and the editor retains module, signature and binder holes. Both parsers now read a signature hole. The generated grammar checks cover it. The printer molds a bare expression at item sort. Losing a brace reclassifies a module keyword as typing would. Unresolved recursive applications keep deferred slots and the names of the applied type. Quoted propositions discard constructor evidence. The laws now check type-member diagnostics even in recursive functions.

The step 1 full run at seeds 1, 7 and 42 found faults. I reran the affected laws after repairs. The theorem recheck, kinds, changed words, exact round trips and elaborated read-back passed. All three 3,000-case elaboration runs passed with more heap. Two failures reproduced on the printing base itself. Typing Order, Agent case 1 inserts a 41,117-byte list member and hits the 30,000-byte recovery cap. Format reading case 15 at seed 1 adds a blank line after the comma in a broken let at width 6. The later private-module read-back failure reduces to `hint type{`, which prints `hint type ? { ?`. Leave that repair for the later line.

## Next

Stevedore repeatedly refused the first push because job j16382-g1 can push only to try/modules-joined. Authorize try/modules-five, then publish the five reviewed tips in order by fast-forward, followed by the handoff. Merge the final printing row when supplied. Recheck the two inherited failures, run the step 5 full suite at seeds 1, 7 and 42, and verify the final trees. Use separate processes for groups of suites to bound heap growth. The large elaboration law needs two processes per 6 GB. Remove this handoff before landing.
