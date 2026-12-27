# What the printing row does differently from dev, in programs

Work in progress; the table follows.

What was compared: `origin/dev` at 74c6167871, and the end of the row, `a7d5f42fe4` (#3649 with
#3605's last commit) with that dev merged in. Not 8cc0930766, the commit that this job was given
as its base: its files are those of #2888 and #2884 alone. The other sixteen are its ancestors, but
its last merge kept none of their code (`git diff 5b75b492fa 8cc0930766` is empty).

Counts so far, over the programs in `hazel-programs/` and small ones (461 in all):

| | dev | end |
|---|--:|--:|
| Formatting changes how an unfinished program is read, of 128 programs cut off in the middle | 40 | 0 |
| Formatting a second time changes the text again, of 72 whole programs | 6 | 0 |
| What the stepper shows, read and shown again, is another text, of 72 whole programs | 70 | 0 |
