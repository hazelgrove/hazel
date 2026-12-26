# The evaluation worker's program

Change the last 2 in `let x = 1 in x + 2` to 3. The page knows which
piece now says 3 and its id. Send that change. Running the key again
would need the caret, clipboard, completions and possibly types, and could
give the 3 a different id. A sample of that expression would then have
nowhere to appear.

The page owns the zipper and history. For each cell key it remembers the
semantic source it last posted, including incomplete tiles. The worker
keeps its own source under that key. The first evaluation sends the
segment. Later ones send `EditIdentity.between` from the last post to the
requested source, even if several keys, a paste, undo, redo or loading a
file intervened. Edits that need no evaluation can wait until that request.
The source comes from the same snapshot as the page's statics, so deferred
checking cannot pair an old run with new text.

Each batch has a fresh increasing request number, also the revision of
every included key. Send the previous revision with each change. Apply the
batch on receipt. Only queue one slice. Apply waiting changes before
starting the uninterruptible type check of the newest version. During
evaluation a newer batch takes over at the next slice. Carry along
other pending cells and route their answers to the original callers.
Acks, streamed entries, results and requests for repair name the revision.
Accept only current answers, also checking the cell's request when the
page applies them. Reject a change against the wrong revision. Repair a
current mismatch once with a full batch. Late messages must never roll
a copy back. Missing acks use the bounded restart policy. After timeout,
fault or replacement a new worker starts empty and its first inputs are
full. Cancel outstanding requests when leaving a slide or restoring
history. Closing a slide or deleting a cell also calls WorkerClient.cancel.
Its empty batch frees all source and evaluation entries on both sides.
Restored pending cells must ask again.

Send settings, root sort, expected type, probe ids and pinned call with
the run. The worker completes and parses with MakeTerm, calls the same
CachedStatics entry point as the page, derives EvalInfo locally and runs
the yielding evaluator. Synthesized holes, delimiters and wrappers derive
their ids from the pieces they belong to, so answers address the same
sites as on the page. Livelit functions cannot cross the wire. Each
side uses its local builtins and context.
Tutorials and exercises stitch multiple editors with page functions.
One editor's segment cannot describe that program, so send the stitched
unelaborated term for those cells. Marshal keeps the browser message flat
even for deep terms. No shared memory is needed.

The worker keeps each source and the last result cache used by the page,
plus one newer result that might still be in transit. The page names
its cache by revision. A miss runs cold. MakeTerm reuses unchanged
definitions using the previous source as a hint. Its program tables keep
up to 8 large and 64 small entries each. Completion sweeps old items.
The independent statics memo holds up to 1,000 keys. These shared
tables age out entries even across slide changes.

In headless release builds after three keys at 4,000 lines, Chromium
retained 323 MiB on the page and 130 in the worker (formerly 367 and
96). Firefox reported 445 and 219 MiB (formerly 497 and 108). These
are Chromium heaps after GC and Firefox memory reports for the window
and worker, respectively. In both, one key posted 109 bytes instead of
4.73 MB. Both pages did less work. With both sides checking types,
Chromium waited 489 ms longer for a result. Firefox took 288 ms less.

## Later, one place to ask for statics

For now the page still checks types. The cursor inspector, completions,
navigation, error marks, projectors, probes, type-directed actions and
stepper depend on immediate answers. Move those reads behind one page
interface with four questions. What is here? Which sites go together?
What problems are there? What should this projection show? Send visible
line errors and types near the caret along with a revision's answer.
On edit invalidate those answers, display no error until current evidence
arrives, and discard stale replies. Recheck the site and revision before
committing a suggestion, too. Refreshing analysis alone can leave Tab
accepting a suggestion from the previous binding. Then editing and
drawing can continue while the worker checks the new program.
