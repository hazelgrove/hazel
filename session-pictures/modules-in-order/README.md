# How modules read in the editor

This piece makes no change to what a program means. It changes what the editor
says and offers about modules, on top of second names (`module N = M`).

- **A module's name used as a type** says that it is a module, and which types it
  has, instead of "not found": `module-as-type`.
- **A hole or a wrong item** in a module or a signature says what goes there, and
  `let`, `type` and `module` are completed in a signature: `signature-hole`.
- **A signature's item** shows its type by the names of the signature, `T` and not
  `T'`, and the name of a sub-module says what it is: `nested`.
- **Go to Definition** on `M.x` finds the name of `x`, as it did for `M.T`, and the
  name lights up with its uses, also those by a second name of the module:
  `second-name`. Where the module has a signature, that is the name in the
  signature.
- **The stepper** shows `module M = ...`, not `let M = ...` (`stepper`), and a type probe
  (Alt+T) stands at a `let` or `module` item.
- **An opened problem** is one sentence, and long types in it wrap.
- **A module of many members**: a message lists five of them and how many more
  there are, as the inspector is one line: `many-values`, `many-types`,
  `many-member`. The type of such a module is still cut off at the end of the line:
  `many-whole`.

Members that a signature leaves out are not offered, listed or found outside the
module, and inside it they are shown like any other: `left-out`, `left-out-inside`.

The pictures are of the release build at 1500 x 950, each in the light and the dark
theme (`-light.png`, `-dark.png`).
