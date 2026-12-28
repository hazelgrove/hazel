# The evaluation worker's program

Change the last 2 in `let x = 1 in x + 2` to 3. The worker needs the new
piece with its id. Repeating the key could choose another id, putting a
probe sample somewhere the page cannot find.

The page owns the zipper and history. On a slide the worker also checks the
types that the page draws and edits with, and `PageReply` carries the selected
ones back. Elsewhere the page checks them itself.
For each cell `WorkerProgram` keeps the last posted source on both sides.
The first request sends the source from the page's completion snapshot.
A deferred refresh keeps the old snapshot with its term. A restored
request can use that pair while the inspector waits for fresh types.
Later requests send `EditIdentity.between` from the last post, including
all changes since then. The worker completes, parses, checks and elaborates
with the same functions as the page. Source, completion and parsed ids
agree. Elaboration preserves the same expression, pattern, rule, label
and signature ids on both sides. Written type and type pattern ids
agree too. Generated types in constructor schemas can have fresh ids.

Each request includes the settings, root sort for source, expected type,
probe ids, pinned call and the id of the probe being stepped. The worker
keeps function values in the samples of that probe. Each side supplies
its own builtins and livelit functions. A cell stitched from several
editors needs the combined unelaborated term instead of a single
segment. A new cell without a first snapshot can also send its initial
placeholder term.

A batch number versions every cell it updates. Each change names its base.
A mismatch rejects the batch. The page resends the current batch in full
once. If the same request arrives again after acceptance, the worker
acknowledges it again. Applying the change twice would invalidate the
copy needed for the reply already on its way. Replies name the request.
Only current replies reach the cells.
A newer batch carries forward any other cells still waiting. The worker
applies the changes immediately and checks the newest batch at the next
slice. Evaluation yields between slices. Type checking cannot yield.

A request can also ask about types. `PageReply.question` names the pieces
the page needs for the caret, projectors and probes. The worker answers
in `Checked`, from the same check used for evaluation. Both sides use
`PageStatics`. See `PageReply.rei`.

`Checking` and `Checked` bracket preparation of each cell. The page pauses
the five-second acknowledgement and twenty-second evaluation deadlines
during this interval, even across an edit. A separate sixty-second limit
bounds a stuck check. A repeated notice cannot start another interval.
A replacement worker starts with full inputs and has fifteen seconds to
acknowledge them.

A slide can receive the check and the result in either order. If only
the value arrives, the page waits half a second for its check before
asking a replacement worker for just the check. Losing the last result
can still give a timeout. Neither loss discards the answer that arrived.
A command can have a shorter deadline than either answer. After 300 ms
it shows a notice. At two seconds the page skips that command with a
notice and goes on with the keys behind it.

Undo and redo cancel outstanding work. Within the same cells both sides
keep their sources and caches. A restored result can display immediately.
A pending cell asks again. Each cell keeps the cache selected by the last
request and up to one newer result in transit. A request names the result
both sides can use. `Resume` allows the evaluator to reuse work from that
revision. Undo to an older program can miss the live cache. In this case
`Samples` names a result that both sides still have. The evaluator starts
cold. Its reply can still describe changes to captured lists and call
arguments against those samples. Leaving the slide or changing the set
of cells releases the copies.
