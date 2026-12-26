# Scratch slides

A scratch slide is a module body. The braces are implicit. For example,

```
let x = 1;
let y = x + 1;
test y == 2 end;
y
```

Expressions can still use `in`, including at the start of a slide. When
you type `in` after an item, the editor turns the item into an expression.
Inside parentheses and definitions the ordinary expression rules apply.

## Open question for Cyrus

Which values should appear by default? Consider this slide.

```
let x = 1; x + 1; test x == 1 end; x + 2
```

1. Show both 2 and 3 with probes and the test's pass mark. This is the
   proposal implemented in ScratchProgram. Manual probes take precedence.
2. Show only 3 and the pass mark. Leave other values to manual probes.
3. Show just the pass mark and let the reader choose every probe.

The editor still has the stepper. The implicit module has no printed brace
or editable tile of its own. Its id is separate from the first item's.
The existing test overlay uses the test reports that evaluation records.

## Other modes

- Code exercises stitch the prelude, implementation and test editors with
  EditorUtil.append_exp. Changing them needs an item boundary at each
  splice and a decision about which private names tests may use.
- Tutorials also stitch editors. Each lesson would need a root for every
  editable fragment and an answer about values shown in read-only examples.
- Derivations use a setup expression followed by a judgement. Keep the
  judgement's derivation sort and specify how setup members enter its scope.
- Theorem exercises join prelude, lemmas and goal. Specify which proofs
  enter the goal's environment and which are graded before changing the roots.

The reference slides share the scratch root. B2T2 and configuration files
remain expressions. The initial scratchpad is empty. For an old reference
corpus, build `test/convert_slides.bc.js` and run it under Node with
`--stack-size=8192 --require ./_build/default/test/idb_stub.js`, the output
directory for the original observations, and the .hz files as arguments.
It rewrites those files in place. The slow ScratchProgram test compares the
saved errors, test outcomes and expression values with the converted slides.
