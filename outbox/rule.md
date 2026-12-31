# Which token owns the ID?

A paste is one replacement. Drop the selected characters. Count old characters before the selection from the start, and those after it from the end. Their distances cannot change. This also handles an empty selection and a copy of the very next word. Pasted characters occupy neither old range.

Match whole tokens at those distances after settling. A tile has one ID shared by its delimiters. The first present delimiter carries it, usually the opener, sometimes a loose `)`. If all the delimiters survive together, so does the first. A loose `=` absorbed by a `let` has no separate ID on the resulting tile.

Distinct surviving starts map to distinct starts, and each new tile has just one first delimiter. Reserve those old IDs and replace any stray uses with fresh IDs. Apply the assignment simultaneously, including to ancestors and all shards. A probe is keyed by ID, so its surviving token is again its sole owner.

In a true join, appending to a name on the left uses the normal typing rule. An operand ending in the old right name takes that name's ID, even after earlier pasted words. The right name wins if both join, as in `Insert.merge_or_noop`. Otherwise use the reader's choice unless the ID is reserved.

A gap on the right could hide a waiting delimiter and would leave the left side unprotected. Settle with both sides visible, then assign IDs before indentation. When a cut retypes a run, as after removing the space in `1 ./x`, the same rule applies with zero displacement throughout.
