# Updating the bundled exercise editors

The example modules under `src/web/exercises/examples` and
`src/web/derivation/examples` store each editor as a `PersistentZipper.t`.
Its `format` field identifies the saved representation. The `zipper` field
contains the serialized editor, including piece IDs and projector state.
The `backup_text` field holds the program text.

When the representation changes, raise `PersistentZipper.current_format`
and update the bundled literals to match. Regenerate the examples in the
repository as part of the change. Hazel rejects submissions and saved
editors from other formats before trying text recovery.

1. Follow the build and export commands in `src/web/Migrate_exercises.re`.
   Check the summary before using the generated files.
2. The exporter checks that parsing and printing preserve the text and
   that decoding the new editor yields the same segment as parsing that
   text. Resolve any failures before replacing the corresponding file.
3. Rebuild, run the exporter again and check for diagnostics. Verify
   projector state and the placement of holes in the updated exercises.

If an editor in the current format is damaged, Hazel reports the damage
and tries its backup text. This can only restore what the text represents.
