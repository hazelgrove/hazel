# What goes in a type hole?

**A limit on adding holes.** In [04](programs/04.hz)–[06](programs/06.hz), inside a function,
`let n = None in ((n : Option(Int)), (n : Option(Bool)))` works.
Replace `None` by `?` and both uses now constrain **one** expression hole.
Even adding `@<?>` to the definition makes the payload shared.
An error is required. The unrestricted fifth law and generalization cannot
both hold. A whole definition of `None` is different from an instance of it.

**Location matters.** In `let f : ? = 2 in f(1)` the error is at the call.
Put that same let inside a function and the error moves to the annotation,
with choices `Int` and `Int -> ?`. A written `?` no longer promises to hide
incompatible uses.

## December 31 rules

**B · Boundary.** Finish a top-level right-hand side or module member before
its clients. Inside a function, keep holes in local lets available through
the end of the body. Include nested anonymous bodies. Solve each named
function separately, even a local one. It may read its lexical context.
A call instantiates the exported type and cannot revise the definition.

**P · Provenance.** As in Zhao et al., *Total Type Error Localization and
Recovery with Holes*, §4, write Γ ⊢ ě ⇒ τ ∣ C or Γ ⊢ ě ⇐ τ ∣ C.
Give each written hole u its own ?ᵤ, each expression hole the type
?ₑₓₚ₍ᵤ₎ and each omitted argument a fresh ?₍ᵤ,ᵢ₎ at use u, slot i.
Constructors participate, including bare `None` in expression position.
Reusing an unknown reuses its parts, e.g. ?ₚ ≈ ?ₗ₍ₚ₎ → ?ᵣ₍ₚ₎.

**C · Evidence.** Collect τ ≈ σ wherever checking requires consistency,
including arguments, patterns, expected results and successful joins.
Keep the source of each demand. Ordinary marking handles concrete failures
(e.g. a heterogeneous list) at their usual sites. Keep the facts inside
such a mark separate from outside demands on the recovery hole.
Unify linked unknowns and merge compatible information recursively using
⊓, keeping alternatives at disagreements. Compare types as visible at
the hole. Expand a local transparent alias if needed. A hidden `X.T` can
be used by that path, never by its representation. A type with no name
or expansion in scope cannot be inserted.

**S · Solution.** If all demands fit, take their most informative common
refinement, unique up to type equality and fresh names. A known shape
like `Int -> ?` counts. Elaborate it now, including at a written `?`.
Show the inferred type in gray at a visible type hole in code or the
inspector. For an expression hole show its type and leave the term empty.
Enter writes the suggestion. At an implicit call show the declared type
(e.g. `[a] -> Int`) and gray `here a = Int`. Hide inserted quantifiers.
A fully explicit call needs no equation.

**F · Conflict.** If no finite in-scope refinement fits, put `!` on the
originating type hole, expression hole or implicit use (identify the slot).
Keep that hole gradual in elaboration. Do not blame the last use.
Show partial fillings in the inspector. Hover previews ordinary marks
with that choice, leaving restores the original, and selecting writes
the type or ascribes the expression hole.

**Chooser convention proposed here.** Take the distinct refinements of
maximal compatible sets of demands, preserving shared parts and keeping
each demand together. Omit a bare `?`, duplicates and unnameable types.
Show where each came from. Sort by canonical type spelling with fresh
variables renamed consistently, independent of ids, frequency and visit
order. Explain a cycle or scope failure even if there is no legal button.

**O · Open.** No shape forced means no error, choice or guessed equation.
An unresolved written hole stays `?`. An open implicit variable runs at
`?` and appears under a fresh name in the inspector. In
`length([None,None])`, show `here a = Option(b)` with no equation for b.
A display name alone cannot be pasted as an unbound type.

**G · Generalization.** Generalize free open variables of every
unannotated let, even a computation, with fresh instances per use.
Exclude variables of the environment, written or expression holes and
variables they keep gradual. An expression hole contributes `etc` to
unknowns in Γ (§4.4), preventing generalization while allowing solutions.
The timing of #3733 is open.

## Five laws

Let O record corresponding types, marks, elaboration and evaluation up to
fresh names and implicit syntax, and A record answers, marks and ordered
choices by origin.

1. Writing the gray types preserves the program's meaning.
   O(writeGray(e)) = O(e)
2. At the same instance, omission and a written hole agree on a solution or conflict, matching their origins.
   Aᵢ ∈ {S,F} ⇒ O(e[f]) ≡ O(e[f@<?>])
3. Reordering uses without changing their demands preserves the answers.
   A(πC) = A(C)
4. Changing only callers leaves the definition under the same context unchanged.
   OΓ(def f ∣ clients₁) = OΓ(def f ∣ clients₂)
5. Replacing a well-typed part by a fresh hole introduces no error **provided the old typing still witnesses a filling with the same sharing and scope**.
   OK(e[t]) ∧ preservesSharingAndScope(t ↦ □) ⇒ OK(e[□])
