# What goes in a type hole?

**The proposed fifth law fails.** [61](programs/61.hz) binds `x` at
`∀a.a` with no holes or errors. Its two uses demand `Int` and `String`.
Replacing the definition with `?` gives [12](programs/12.hz). Rejecting
a bare variable would add an error. **Use the fallback** in G.
[05](programs/05.hz) and 12 both stay unmarked, without a suggestion.
[06](programs/06.hz) still has a conflict on the written argument.

**Moving a let can move the error.** In `let f : ? = 2 in f(1)` the error
is on the called `f`. Inside a function, both `2` and the call constrain
the annotation. It gets `!` with choices `Int` and `Int -> ?`.

## December 31 rules

**B · Boundary.** Outside functions, solve each let or module member
alone, before its clients. Inside a function, collect demands on holes
in local lets through the end of the body, including nested anonymous
functions. Solve each named function separately in its lexical context.
Calls instantiate the exported type and cannot revise the definition.

**P · Provenance.** Following Zhao et al., *Total Type Error Localization
and Recovery with Holes*, §4, write $\Gamma\vdash\check e\Rightarrow\tau\mid C$
or $\Gamma\vdash\check e\Leftarrow\tau\mid C$. Give each written type hole
$?_u$, expression hole $?_{\mathrm{exp}(u)}$ and omitted argument $?_{u,i}$
its own origin (site $u$, slot $i$). Include the element of `[]`.
Apply the same rule to constructors. Bare `None` is a use except as a
whole polymorphic definition or where a polymorphic value is expected.
Reuse the same parts each time, e.g. $?_p\approx {?_{\to L(p)}}\to {?_{\to R(p)}}$.

**C · Evidence.** Collect $\tau\approx\sigma$ with sources from arguments,
patterns, expected results and successful joins. Ordinary marking handles
concrete failures such as `[1,true]`. Keep facts inside a mark separate
from outside demands on its recovery hole. Unify linked unknowns and
merge compatible parts with $\sqcap$. Keep alternatives separate.
A gradual `?` cannot reconcile contradictory demands. Expand local
transparent aliases if needed. Use a hidden type only by a visible name
like `X.T`. Never expose its representation.

**S · Solution.** Take the unique shape forced by all demands, up to type
equality and fresh names. Leave unconstrained parts open. A shape like
`Int -> ?` counts. Elaborate the solution immediately, even at a written
`?`. Show it in gray wherever the type hole is visible in code or the
inspector. At an expression hole show its type and leave the term empty.
Enter accepts the suggestion. For implicit calls show the declared type
(e.g. `[a] -> Int`) and gray `here a = Int`. Hide inserted quantifiers.
A fully explicit call needs no equation.

**F · Conflict.** For one shared unknown, if no finite in-scope refinement fits, mark the
originating type hole, expression hole or implicit use (identify the slot)
with `!`. Follow parts back to their source. Elaborate that hole at `?`.
Hovering over a partial solution previews ordinary marks. In 08,
`Int -> ?` marks `2`, while `Int` marks the called `f`. Leaving restores
the original. Selecting writes the type or ascribes the expression hole.

**Proposed menu rule.** Offer the distinct refinements of maximal
compatible sets of demands. Preserve shared parts and keep each demand
together. Omit bare `?`, duplicates and unnameable types. Show the
sources. Sort alphabetically by canonical type spelling with fresh
variables renamed consistently, independent of frequency, ids and visit
order. Explain a cycle or scope failure even if no choice remains.

**O · Open.** No forced shape means no error, choice or guessed equation.
An unresolved written hole stays `?`. A free implicit variable runs at
`?` and has a fresh name in the inspector. In `length([None,None])`,
show `here a = Option(b)` with no equation for `b`. A fresh display
name is explanatory. Only offer insertions expressible in scope with
the same sharing.

**G · Generalization.** The **let** generalizes an unannotated definition,
even a computation. Each use instantiates that scheme. For `let x = ?`
(including a member without a signature), could **one definition** serve
all uses? Compare their demands within B after unfolding transparent
types. On agreement apply S using visible names, preserving explicit
type applications. If demands differ, stay at `?` without error, gray text
or choices. Each use still constrains surrounding unknowns. Never
quantify them at this let.

A written type hole (`let x : ? = …`, `None@<?>`) stays shared.
So does a hole in part of a definition. In `let p = (?,1)` the first
field has no let of its own. Demands on it must agree within B.
An expression hole adds `etc` to unknowns in $\Gamma$ (§4.4), allowing
solutions but blocking their generalization. The timing of #3733 is open.

## Five laws

Let $O$ record corresponding types, marks, elaboration and results up to
fresh names and implicit syntax. Let $A$ record answers, marks and ordered
choices by origin. $D_\Gamma(f,e)$ observes the definition of $f$ with clients $e$.

| Law | Formula |
|---|---|
| Writing out gray types preserves all observations. | $O(\mathrm{accept}(e))=O(e)$ |
| At the same instance, omission and a written hole agree on a solution or conflict, matching their origins. | $A_i\in\{S,F\}\implies (O,A)(E[f])\equiv (O,A)(E[f\text{@}\langle ?\rangle])$ |
| Reordering uses without changing their demands preserves answers. | $A(\pi C)=A(C)$ |
| Changing only callers leaves a function unchanged. | $D_\Gamma(f,e_1)=D_\Gamma(f,e_2)$ |
| Replacing a whole unannotated definition adds no error if the surrounding typing is preserved, and any suggestion must admit every use. | $\mathrm{OK}(P)\land\mathrm{stable}(P,P')\implies\mathrm{OK}(P')\land\forall g\in\mathrm{suggestions},\ D\subseteq\mathrm{Inst}(g)$ |

Here $P'$ replaces the right-hand side by `?`, $D$ lists demands, and
stability requires unchanged surrounding schemes, scope and shared
constraints. The unconditional claim fails even with the fallback if
`etc` prevents an enclosing function from generalizing before an explicit
type application. See [the replacement checks](programs.md#replacing-a-definition).
