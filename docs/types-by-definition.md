# Types by definition

Change `let x = 1` to `let x = 2`. We need a new elaboration of that
definition. The following `let y = x + 1` can keep its analysis. Change
the first literal to `true` and we must check the second definition too.
Rename an unrelated variable and the inspector at `y` must immediately
show the new name.

## Keep the downward result

The split already exists in Statics. Before descending into the body,
`let_binding` gives the definition's infos and elaboration, its pattern,
the type to check the pattern against, the entries it binds and the
decisions about recursion and checking against a signature. Keep this
local result, before the scope contributes anything. Key it by the
source binder and definition including ids, the checking inputs
(including any expectation from a signature), probes and operator mode.
The parser shares unchanged terms. Keep only the previous walk as input
to the next one.

The other inputs are the meanings of names. Check the names in the item
against the incoming context, including unsuccessful lookups, constructors
and roots of paths. Follow the types of bindings too. A written name
depends on what is visible, a resolved name on its binding site. In
`type T = Int in type U = T in let a : U = 1 in type U = Bool in a`
the last use still depends on the *first* U and through it on T.
If we cannot justify reuse, run the ordinary rule.

An unchanged context and ancestor path keep the original info objects.
If a new analysis exports the same entries, share its old outgoing context
too. Otherwise `Ctx.retail` and `Info.map_ctx` bring the local contexts
forward, including those inside label inference. Retain the elaboration
object so evaluation can reuse it. An edit can preserve ids, so comparisons
include signed zeros even in a proof type.

## Finish on the way back

Walk the chain with an explicit stack of pending finishes. The tail gives
the actual type and elaboration to the innermost finish. Each finish runs
the same rule as whole-program checking, including scope exit, co-context
combination, probes and casts. In particular `let_finish` checks the
binder with the actual uses below it. That is where unused warnings,
recursive uses and the pattern infos belong. The root info is made with
the actual body. There is no provisional hole, second warning pass or
parallel account of which type escapes. A binding whose incoming analysis,
probes and uses all agree keeps its finished result too. Co-contexts are
maps by name with the uses of each name in traversal order.

A module literal uses the same mechanism recursively. The existing module
rule determines exports and expectations, feeds each member the scope
from earlier members and finishes in reverse order. A changed enclosing
module can reuse definitions inside it, including in nested modules and
in expression members containing chains. Signature construction, checking
and path resolution stay with the module rule. A `Mod` root takes this same
path. Caret auto-probe follows the cursor into a module's members too.

## Cost and ownership

`CachedStatics` carries one walk per editor. A worker starts its own.
In release Chromium, loading 4,000 simple bindings grew the live JS heap by
58.5 MiB in a chain and 52.6 MiB in a module, including the parsed text,
infos and editor syntax. On the layout base with a larger stack these
were 55.7 and 49.8 MiB. These measurements include the editor model
after garbage collection and exclude the DOM.

Each key visits the items, checks any changed inputs and rebuilds enclosing
nodes. Start with the previous map of binding infos, retire deleted ids,
replace changed entries and combine it with the enclosing and other infos.
Shard ids, warnings and errors still take whole passes. Allow for map
operations, the size of co-contexts, types and signatures, and analysis
of changed definitions. A type change may bring every later context forward.
The edit law checks the result against a whole walk. The scaling check
counts actual calls of `let_binding` independently of wall time.

## When hole inference lands

Ask at `Statics.standalone` whether a definition or scope is solved alone
(`Alone`). A scope `Within` an enclosing definition must run with it.
Publish only the final walk after solving, never a result with an open
unknown. The solver can share `DefinitionInputs` across its repeated walks by
checking the source and expected type and validating the recorded names
against the current context.
