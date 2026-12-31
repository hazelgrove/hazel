# What goes in a type hole?

**Adding a hole can add an error.** Inside a function,
`let n = None in ((n : Option(Int)), (n : Option(Bool)))` works.
Replace `None` by `?` and both uses constrain **one** expression hole.
Even adding `@<?>` to the definition makes the payload shared.
[Programs 04–06](programs.md#when-inserting-a-hole-changes-sharing)
contradict the unrestricted fifth law. A bare polymorphic definition
and an instance with a hole have different sharing.

**Moving a let can move the error.** In `let f : ? = 2 in f(1)` the error
is on the called `f`. Inside a function, both `2` and the call constrain
the annotation. It gets `!` with choices `Int` and `Int -> ?`. A written
`?` no longer guarantees that incompatible uses pass.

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

**F · Conflict.** If no finite in-scope refinement fits, mark the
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

**G · Generalization.** Generalize free open variables of every
unannotated let, even a computation, with fresh instances per use.
Exclude variables of the environment, written or expression holes and
variables they keep gradual. An expression hole contributes `etc` to
unknowns in $\Gamma$ (§4.4), preventing generalization while allowing
solutions. The timing of #3733 is open.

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
| Replacing a well-typed part with a fresh hole adds no error if scope and sharing of instances are preserved. | $\mathrm{OK}(E[t])\land\mathrm{sameScopeAndSharing}(t\mapsto\square)\implies\mathrm{OK}(E[\square])$ |
