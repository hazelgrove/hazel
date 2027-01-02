# Hazel Programs

This directory contains Hazel programs in plain text (`.hz` files) for various purposes.

## Directory Structure

```
hazel-programs/
├── docs/
│   ├── reference/   # THE documentation-mode slides (compiled into src/docslides)
│   └── b2t2/        # THE B2T2 table-API slides (compiled into src/b2t2)
├── exercises/       # Exercises-mode code and theorem exercises, .hzt (see exercises/README.md)
└── tutorial/        # Tutorial-mode lesson sources, .hzt (see tutorial/README.md)
```

## File Format

Hazel programs use the `.hz` extension and contain plain text Hazel syntax.
Every `.hz` file here must parse (the corpus tests check that). Tutorial
lessons and exercises, which mix prose with `@`-marker sections, use `.hzt`.

```hazel
# Example: recursive function (requires arrow type annotation)
let length : [Int] -> Int =
fun xs ->
  case xs
  | [] => 0
  | hd::tl => 1 + length(tl)
  end
in length([1, 2, 3])
```

**Note**: Hazel has no `let rec` keyword. Recursion works automatically with arrow type annotations.

## Comments

Write `# a note` to comment out the rest of a line. Further hashes on
that line are ordinary text. Leave the space in `# (a note)` if you want
a line comment.

Use `#( … )#` for a block. Code can follow the closing pair on the
same line. Blocks can span lines and nest.

```hazel
1 # the next line still runs
+ #( a block
      #( inside another )#
  )# 2
```

Inside a block, every `#(` and `)#` counts, even inside apparent strings.
In running code, strings and quoted labels protect their hashes. If a
block has no matching close, only its opening line is commented out.
Tab at the end of that line accepts the missing close.

In the editor, Enter inside a line note continues it with `# `. Enter at
its end returns to code. Type `#` over selected code to surround it with
a block. If the selected delimiters would change where the block ends,
the editor offers to toggle whole lines instead. Cmd+/ (Ctrl+/ on other
platforms) toggles whole lines directly.
Typing `(` immediately after the opening hash supplies the closing pair.
Pasting keeps the text as supplied.

## Running Programs

```bash
# From repository root:
./hazel run hazel-programs/docs/reference/basic-reference.hz

# Or from stdin:
cat hazel-programs/docs/reference/basic-reference.hz | ./hazel run -

# Check for type errors:
./hazel analyze hazel-programs/docs/reference/basic-reference.hz
```

## Directory Details

### `docs/`
The committed text of the shipped slides: `reference/` is embedded by
`src/docslides`, `b2t2/` by `src/b2t2`. Editing a file here changes the slide.

### `exercises/`
The Exercises-mode code and theorem exercises, one `.hzt` per exercise,
embedded by `src/web` (listed in `ExerciseSettings_base.re`). The format is
in `exercises/README.md`.
