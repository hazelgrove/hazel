# Livelit slides made by script (^tickets 994, 998)

- `make_pinball.py <out.hz> ast|aside`: the two pinball slides
  (`hazel-programs/docs/livelits/pinball.hz`, `pinball-aside.hz`), from pinball's Hazel rules in a hazeljs-examples
  checkout (`~/hazeljs-examples-ports/pinball/rules`) and `history_livelit.hz` (the history table).
- `make_ops.py <World draw module>`: one of Gnome world's drawing modules (`~/hazeljs-examples-ports/world/draw`,
  branch `draw-ports`) made pure: its buffer the list of numbers written so far, which each function takes and returns.
- `make_dig.py <out.hz>`: the Gnome Dig slide (`gnome-dig.hz`), World's gnome drawn on a `<hazel-canvas>`.
- `make_world.py <out.hz>`: the Gnome World slide (`gnome-world.hz`, ^ticket(1018)), built bit by bit from Gnome world's rules and drawing, its model foreign.
  (^ticket(1074)) Its state is foreign data behind a `ForeignRef` that `init` allocates: `Model` is the ref, the record is `State`.

Keep comments out of expressions, and a quote in a comment closed on its own line (hazelgrove/hazel#3017).
