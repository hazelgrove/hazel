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

Bring local contexts forward with Ctx.retail and Info.map_ctx, including
contexts inside label inference. Ancestors must agree or be updated too.
This way every reader gets current infos, even before moving the cursor.

## Finish on the way back

Walk the chain with an explicit stack of pending finishes. The tail gives
the actual type and elaboration to the innermost finish. Each finish runs
the same rule as whole-program checking, including scope exit, co-context
combination, probes and casts. In particular `let_finish` checks the
binder with the actual uses below it. That is where unused warnings,
recursive uses and the pattern infos belong. The root info is made with
the actual body. There is no provisional hole, second warning pass or
parallel account of which type escapes. Keep the final shard-id pass.

A module literal uses the same mechanism recursively. The existing module
rule determines exports and expectations, feeds each member the scope
from earlier members and finishes in reverse order. A changed enclosing
module can reuse definitions inside it, including in nested modules and
in expression members containing chains. Signature construction, checking
and path resolution stay with the module rule.

A key still visits the chain, rebuilds enclosing nodes and assembles the
info map. Budget a pass over items and local infos plus map operations,
dependency checks, any scope and signature work, and analysis of changed
definitions. This does not bound the size of co-contexts or types. Check
the result after each edit against a fresh whole walk, and count actual
definition analyses separately from wall time.

## When hole inference lands

The editor owns one previous walk. A worker or second editor starts its
own. The decision to store a definition belongs at one boundary. With
inference, ask there whether the definition or scope is solved alone
(`Alone`). A scope `Within` an enclosing definition must run with it.
Publish only the final walk after solving, never a result with an open
unknown. The solver's repeated walks can use the same check of the
source, expectation and names against the current context.
