# When the text determines the program

Read against `origin/try/2888-with-2695` at `8f0af62508`. The reference here is the same characters entered one at a time from an empty expression editor. A hole added by the editor is shown as □. Syntax errors and type errors need not mean a delimiter is missing.

## Where an edit escapes the whole reading

**Backspace can be a paste.** At the end of `"let x = 1 in x"`, Backspace removes both quotes and puts the code `let x = 1 in x` in their place. The old window sees one string. The new one sees just the last `x`. Neither sees a delimiter. This is a missed *trigger* even if local assembly succeeds.

* `Destruct.outer → unwrap_quote` calls `Settle.type_text`. This repeatedly inserts, settles and runs triggers. Its calls of `Settle.go` default to identity for reassociation. There is local remolding, sometimes including a rescan, but no `Reassociate.finish`.
* `Perform.settle` supplies `Some(was)` for Insert or local ByChar/BySmart deletion with no real selection. It tests the action constructor, not how much code the action changed. `go_with` first tries the old repairs. It decides whether to call `finish` from the input **before** those repairs.
* `changes_delimiters` takes at most one word and eight tokens per side from each version and asks for membership of each (id, shard index, spelling) in three words and 24 tokens per side of the other. Secondary pieces end a word, grout is skipped, projectors cost a token but contribute no delimiter. It checks both directions. This is neither an ordered comparison nor a test of the region replaced. Increasing either constant cannot cover an arbitrary string. Backspace after a fold can expose arbitrarily much syntax too (`Triggers.destruct`).

### Which paths run the check

| Edit | Last opportunity to read the whole |
|---|---|
| Single key as above | The window sees the result of merging, `Insert.read_on`, local rescan, molding and `Settle.recut`. An adjacent split or join can be visible on either side. A run of touching symbols has no eight-token limit. |
| Selection replaced, wrapped, cut or deleted, token or line deletion, Put_down, Introduce, Reparse | No window. Cut uses Destruct. Dragging to select is Select/Resize in CodeEditable, with no text edit until a subsequent action. With an active selection `around_selection` puts the content back, settles, reassociates and retakes a range by counting non-grout pieces. Put_down disables merging. |
| Paste, including multiple lines and accepted parsed buffer resolved to Paste | Cached segment, fast parse, splice and character fallback converge on `go_thorough`, with no window. `settled` tells Segment which children can be reused. Thorough changes the old fallback guard. It is not a different whole reader. |
| Completion | Next parses chip text with protected holes. One and All splice CanonicalCompletion output through SpaceNormalize and Materialize.rezip. All also closes empty pairs. All three reach the no-window branch. A Tab dispatched as an ordinary insertion instead follows that action. |
| Projector action | Action.is_edit includes SetSyntax, SetIndicated and RemoveIndicated. They have no window. Model changes and focus do not enter. Automatic projection or probe expansion happens **after** reassociation. `Settle.trigger` settles the expansion without a callback. |
| Comment toggle | Single-line comment supplies the callback. Uncomment and multi-line retyping use `type_text` without it. Perform skips a second settle. |
| Assistant | A parsed suggestion released to the right gets an explicit callback. Structural actions skip the outer settle. CompositionGo.splice, destruct and projector revalidation use bare Settle.go, as do CompositionView.fold_terms and AgentToolCallHandler's direct projector changes. An inserted fragment may itself have been parsed, which says nothing about its new neighbors. |
| Undo and redo | History.Update.restore restores the page and focus. It neither replays the edit nor performs a new reading. Layout, pointer movement and ordinary selection also skip it. |

All callback paths are subject to the physical no-change guard in Settle.go. A displayed suggestion is excluded by `clear_buffer`.

**Simplest safe trigger.** At each committed code change, after token boundaries and any trigger expansion are known, unconditionally try the whole reading. Include internal callers which inspect statics before returning to Perform. Reuse the common settle path with a distinction between an intermediate operation and a commit. Avoid recursively finishing the reader's own internal steps. An optimization needs a proof that the whole affected token stream and its entry context are unchanged. Even an exact diff restricted to multi-form delimiter spellings misses changes of sort. Rebuilding from stale token boundaries is a separate problem.
