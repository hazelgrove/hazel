# Shared DefStatics item checker

This isolates the checker boundary on the pinned compiled browser bundle. Use the compact README setup, adding position37, graph37 and discover37 to the overlay copy. The three jobs are correctness audits in the ordinary driver. No timing here compares engines.

* position37 builds an index of name to persistent position tree from ordinary exports. For a known edit to binder 1 it replaces only that position. It checks eight names against independent recomputation on common expression IDs and checks the retained initial version. The audit itself scans the items to record lexical positions. It calls c_B (calc_plain_item) on positions 6 and 198 with the initial scope plus the visible a entry if present.
* graph37 adds two Adapton thunks (bRf), one input cell (bRd and bRe), and one root demand (aw0). Both positions see the same candidate binders in these fixtures. A leaf subscribes via a$f only when the initial ordinary d_free includes a. This includes a failed lookup. The root returns the pair of item records. The leaves keep their original nodes, settings and probe IDs. Only the visible binding can change.
* The three fixtures exercise missing to present, integer shadowing with 50 double readers, and float to integer shadowing. Only two positions participate in the small graph, even in the 50-reader fixture. Compare representative ID, ordered error and warning IDs, exports, free expression names and free type names with ordinary items. The ordinary result separately checks ordered diagnostic payloads and elaboration against a history-cleared run. These checks do not validate complete graph maps, elaborations, editor consumers, modules or general edits.

The initial free lists, position index and visible binding come from the ordinary run. A standalone graph still needs independent read discovery, input routing, output composition and a versioned lookup interface for consumers. The audit performs its scans outside the graph. No end-to-end complexity claim follows from leaf counts.

## Discovering a dependency on a missing name

The discover37 variant removes the initial free-list test. During the two leaf callbacks only, the compiled Bg lookup for a reads the input cell even if it currently contains no binding. The cell stores either a visible entry or absence. The ordinary initial scope handles absence and other names. A temporary recursion scope is accepted only when its one new declaration cannot mask a. The hook is cleared in a finally block. See discover37/patch and discover37/root.js.

The experiment still knows which name can change and which positions share candidates. It does not project the context stored on expression records. In particular, the checker receives the seed scope, and its lookup is intercepted. Never expose those records to editor clients without separately resolving the requested context. A passing item summary is insufficient for this.
