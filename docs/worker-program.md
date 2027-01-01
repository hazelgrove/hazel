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
agree, as do expression and pattern ids in the elaboration. Internal
types in constructor schemas can have fresh ids.

Each request includes the settings, root sort for source, expected type,
probe ids and pinned call. Each side supplies its own builtins and livelit
functions. A cell stitched from several editors needs the combined
unelaborated term instead of a single segment. A new cell without a
first snapshot can also send its initial placeholder term.

A batch number versions every cell it updates. Each change names its base.
A mismatch rejects the batch. The page resends the current batch in full
once. Replies name the request. Only current replies reach the cells.
A newer batch carries forward any other cells still waiting. The worker
applies the changes immediately and checks the newest batch at the next
slice. Evaluation yields between slices. Type checking cannot yield.

A request can also ask about types. `PageReply.question` names the pieces
the page shows something for: at the caret, projectors and probes. The
worker answers in `Checked`, from the check it evaluates with and through
the same `PageStatics`. See `PageReply.rei`.

`Checking` and `Checked` bracket preparation of each cell. The page pauses
the five-second acknowledgement and twenty-second evaluation deadlines
during this interval, even across an edit. A separate sixty-second limit
bounds a stuck check. A replacement worker starts with full inputs.

Undo and redo cancel outstanding work. Within the same cells both sides
keep their sources and caches. A restored result can display immediately.
A pending cell asks again. Each cell keeps the cache selected by the last
request and up to one newer result in transit. A request names its cache
by revision. Older history can miss this cache and run cold. Leaving the
slide or changing the set of cells releases the copies.

The same revision identifies captured bindings and call arguments. For
each matching slot in a sample, the worker can flag an unchanged value
for reuse. For lists, unchanged elements and separator ids can be reused
even when the list itself has a fresh id. The page expands the result before
showing it or saving it as a base. A missing cache simply means sending
full entries.
In the type answer, ancestor lists share numbered tails like scopes.
