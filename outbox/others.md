What can I do with a hidden argument?

In [Agda’s Emacs mode](https://agda.readthedocs.io/en/stable/tools/emacs-mode.html), C-c C-x C-h switches the display of hidden arguments. Try it when asking for the type of a term. This is a global display command. It cannot open just one call in the buffer. Elaborate and Give can write a normalized term into a goal, but that fills the goal.

In [Lean](https://lean-lang.org/doc/reference/latest/Interacting-with-Lean/), try `set_option pp.explicit true in #synth HAdd Int Int Int`. The answer exposes the nested instance. You can limit the option to one command. Its output has no source caret. Writing [`@f`](https://lean-lang.org/doc/reference/latest/Terms/Functions/) changes how arguments are supplied straight away.

In [Idris 2](https://idris2.readthedocs.io/en/latest/reference/debugging.html), `:set showimplicits` exposes argument values in REPL output. It helps distinguish two terms printed alike. It cannot leave the answer at a particular call for the next edit.

A [VS Code inlay hint](https://code.visualstudio.com/api/references/vscode-api#InlayHint) can carry edits. Double-click accepts them. The displayed label and the text to insert can differ. A parameter name can help explain a positional argument even in a language without named arguments. You cannot arrow into the label and change a letter before accepting it.

For Hazel the useful distinction is between an explanation and something you can write. A chosen module such as ShowInt can be both. A cast with no source spelling can only be the former.
