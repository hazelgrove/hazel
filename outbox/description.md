A paste now leaves each surviving token with its original ID and probe. This applies to both sides of the caret, including pastes over a selection and the paste in a copy or move.

A token survives if the same characters still make the whole token at their translated positions. Several delimiters on one tile share an ID. A delimiter absorbed by another form has no separate ID, and a real join such as `le` before `x` changes the token. Undo restores the IDs in its snapshot.

The editor can briefly read `ax` while pasting `a(` before `x`, or a keyword while pasting `fix ` before the `x` in `[x]`. Assign the IDs once after settling, whichever reader handled the paste. Cutting the space in `1 ./x` can also retype the unchanged `x`, so the same rule applies when the editor rereads a token run.

The typing laws track the original characters, including repeated symbols, and check live probes as well as IDs.

Fixes #3924
Fixes #4009
Replaces #3753
