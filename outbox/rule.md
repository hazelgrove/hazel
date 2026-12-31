# Which token owns the ID?

A paste is one replacement. Give each character of the old program its original position. Characters strictly before the replacement stay where they were. Characters after it stay the same distance from the end. The selected characters disappear, and each pasted character is new, even in a copy of the very next word.

Match the old and settled readings at those positions, from the outside in. A token survives when the whole interval still makes the same token. A tile owns one ID, however many delimiters it has. The first delimiter present carries it. Usually that is the opener, as in `Reassociate.own_id`. A loose `)` can own an ID too. If all its delimiters survive together, so does the first. A later delimiter taken by a different form has no separate ID that could follow it. In particular a loose `=` and a `let` that takes it cannot both name the resulting tile.

This gives a partial one-to-one assignment. Distinct old starts on either side map to distinct starts, and each new tile has just one first delimiter. Reserve the old IDs for those matches and freshen any other pieces still holding them. Apply the assignment at once, including to ancestors and any other shards of the same tile. An old probe is keyed by that ID. Its token is now its sole owner, even if a temporary token took the ID or the intermediate reader discarded it. No search for an equal word is involved.

A name appended to on the left of the paste keeps its ID by the normal typing rule. A name extended on the right of the paste keeps its ID even when earlier pasted text separated from it. As in `Insert.merge_or_noop`, this right name wins if both join. Otherwise keep the reader’s choice unless the ID is reserved. An opener that takes a missing delimiter supplies the form's ID.

A cut can itself retype a run, as when removing the space in `1 ./x`. In this smaller operation the text is identical on both sides of the rereading. The same rule applies with zero displacement everywhere.

A gap on the right would stop a temporary word like `fi` plus `x`. It would also hide real closing brackets and waiting delimiters from the reader. It would do nothing for symbols recut on the left, or for forms opened and closed again away from the caret. Settle with both sides in view, then assign IDs once, before indentation uses them. This leaves tokenization, the caret and the syntax tree to the existing readers, including the clipboard cache and fast paste.
