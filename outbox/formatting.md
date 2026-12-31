# Who chooses the line breaks in Hazel?

Today Cmd/Ctrl+S runs **Normalize Spacing** by default. Add Shift for **Pretty Print**. [#3377](https://github.com/hazelgrove/hazel/pull/3377) calls them **Tidy Spacing** and **Reformat**.

I replayed 12 [table slides](../hazel-programs/docs/b2t2) key by key on `e6e514c219`. With Auto re-indent on, Hazel supplied the original indentation on all 12. Tidy kept every line break. Reformat changed breaks in all 12 and matched `hazel format` in **11 of 12**.

| Slide excerpt | nrows | ncols | getValue |
|---|---|---|---|
| Retyped | `test`<br>&nbsp;&nbsp;`nrows([]) == 0 end` | `(x::xs)` | `(name="Bob", age=12).name` |
| Tidy Spacing | `test`<br>&nbsp;&nbsp;`nrows([]) == 0 end` | `(x :: xs)` | `(name = "Bob", age = 12).name` |
| Reformat | `test nrows([]) == 0 end` | `(x::xs)` | `(name= "Bob", age=12).name` |
| `hazel format` | `test nrows([]) == 0 end` | `(x::xs)` | `(name="Bob", age=12).name` |

## Four choices

* **One layout rule or several?** Should every command space `::` alike? [#3820](https://github.com/hazelgrove/hazel/issues/3820) asks for `x::xs` everywhere. The space before `"Bob"` shows the mismatch in [#3952](https://github.com/hazelgrove/hazel/issues/3952) after [#3963](https://github.com/hazelgrove/hazel/pull/3963) merged. [#3947](https://github.com/hazelgrove/hazel/pull/3947) tests agreement.
* **When?** Enter after `test` indents the next line. Should saving join the lines, or only Reformat? [#3377](https://github.com/hazelgrove/hazel/pull/3377) and [#3379](https://github.com/hazelgrove/hazel/pull/3379) cover shortcuts. [#3208](https://github.com/hazelgrove/hazel/pull/3208) addresses Enter and closing a block ([#3500](https://github.com/hazelgrove/hazel/issues/3500)). With Auto re-indent off, other lines must stay put.
* **What stays?** If Reformat joins the getValue test lines, must `# Using projection #` stay on its own line above them? [#3959](https://github.com/hazelgrove/hazel/pull/3959) covers comments and patterns.
* **A width target or no limit?** In nrows, `hazel format` prints `let ensures` on one line at 80 columns, six at 40. [#3754](https://github.com/hazelgrove/hazel/pull/3754) groups expressions that fit. [#3959](https://github.com/hazelgrove/hazel/pull/3959) counts display columns.

## Other formatters

All four run on command. Editors can format on save and indent on Enter.

| Formatter | Style | Line breaks and comments | Columns |
|---|---|---|---|
| [OCamlformat](https://ocaml.org/p/ocamlformat/0.29.0/doc/manpage_ocamlformat.html) | Profiles | Reflows code. Comment wrapping is optional. | 80 by default |
| [Rustfmt](https://github.com/rust-lang/rustfmt/blob/main/Configurations.md) | Configurable | Reflows code. Normally leaves comments unwrapped. | 100 by default |
| [Gleam](https://github.com/gleam-lang/gleam/blob/main/format/src/lib.rs) | One style | Blank lines can split a list. Comment text stays. | 80 |
| [Elm](https://elm-radio.com/episode/elm-format/) | One style | A break makes a list vertical. [Doc comments](https://github.com/avh4/elm-format/blob/master/elm-format-lib/src/ElmFormat/Render/Box.hs#L655-L706) get formatted too. | No limit |

## Recommendation

**Keep the teacher’s line breaks until they ask for Reformat.** That lets a class follow one step per line. Share one set of rules. Enter indents, Tidy also fixes spacing, and Reformat gives the same layout as `hazel format` at 80 columns. Use `x::xs` everywhere and keep comments intact beside or above their code.

Leave the text alone when someone pauses, leaves a line or saves. Have Hazel handle Cmd/Ctrl+S quietly so the browser’s Save Page dialog stays closed.
