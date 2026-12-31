"""Run once from the old checkout with python3 scripts/migrate_type_projections.py.

These are the checked type projections in Hazel's own examples. The old
spelling alone can't distinguish them from paths through modules. Include
context where both occur in the same file, and include the pieces of programs
produced by test generators. Each .. marks one dot to double in the original.
"""

from pathlib import Path
import re

EXAMPLES = {
    'docs/modules.md': ['S..T'],
    'docs/parameterized-types.md': ')..b )..a A..b A..a T..a )..x )..y a..x'.split(),
    'hazel-programs/docs/reference/tuples.hz': ['Person..favorite_color', 'Person..age'],
    'test/Test_CursorInspector.re': ['S¦..Point'],
    'test/Test_ErrorPrint.re': ['type M = { type T = Int } in let x : M..T', 'let v : m..T', 'let y:m..T'],
    'test/Test_ExpToSegment.re': ['}..T'],
    'test/Test_Menhir.re': [')..Int', 'M.T(y)..z'],
    'test/Test_NestedTypes.re': [')..a'],
    'test/Test_RoundtripFuzz.re': ['T..a'],
    'test/Test_Typ.re': [')..l', 'this.M.F(Int)..t', '(a=Int, b=Int)..a,'],
    'test/Test_TypWalk.re': [')..x', 'T..x', 'T..x0', 'T%d..x'],
    'test/Test_TypingOrder.re': [')..a'],
    'test/Test_VarHighlight.re': ['}..T', ')..item', 'A..item', 'S..M..T'],
    'test/evaluator/Test_Evaluator_ModuleLaws.re': ['name ++ "..T"'],
    'test/evaluator/Test_Evaluator_Modules.re': [
        'R..F', ')..T', '(Int)..slot..key', '(Int)..x', '(Bool)..x', '())..x', '(x=Int))..x', ' T)..x',
    ],
    'test/statics/Test_ModuleDesign.re': [
        'T..a', 'T..b', 'Counter..T', 'U..T', 'u..t', 'M..b', 'type M(a) = { type T = a } in (1 : M..T)',
    ],
    'test/statics/Test_Statics_AliasConstructors.re': ['P..t', ')..t', 'P..a', '"..t"'],
    'test/statics/Test_Statics_AlphaRenaming.re': ['"..Element = 1 in "'],
    'test/statics/Test_Statics_EntrySpellings.re': ['").." ++ E.label(index)'],
    'test/statics/Test_Statics_FamilyMeet.re': [')..x', ')..y'],
    'test/statics/Test_Statics_Kinds.re': """
        A..x x..a Self..x )..y S..x S..y )..z A..a S..a )..b S..b )..c )..a
        }..Q b..a P..b )..x A..b A..d T..d )..? ?..a a..b b..c c..d a..c
        A..c }..b }..a R..T R..M )..M R..Self..T T..b S..T p..T )..q )..k
        P..t R..N P..m m..T S..P P..T P..U S..A A..P P..Q Q..U R..P P..X
        X..a )..v m..t Q..a R..F R..G )..F S..U A..y )..^ A..? R..b b..x
        a..x a..y R..P..Self..T P..Q..T R..M..T )..M..T R..N..T A.T..a
        b=T..a Z(T..a F(T..a
    """.split() + [
        'type Self=R;type F(a,b)=[Self..F(_,b)(a)]',
        'typ(t) ++ ".."', '"..a"', 'type M(a) = { type T = a } in (1 : M..T)',
        'type M = {type T = Int; let x : M..T', '(k = (T=Int)).k in (true : M..T)',
        'type U = A..T', 'let x : N..T', '1 : T..a', 'b = T..a', 'true : T..a',
        'p : p..t', 'true : p..t', 'Option(Int); let y:p..t',
        'Int)({});let y:p..t', 'p:I({});let y:p..t', 'p:X.A;let y:p..t} in 0',
        'type A=B};let p:X.A;let y:p..t', 'q = true in (true : t..x)', 'p=1) in (true : t..x)',
    ],
    'test/statics/Test_Statics_Modules.re': """
        pt..x T..T }..T )..T MS..T S..U P..x T..b A..b S..T )..b MT..T }..G R..F )..F
    """.split() + [
        'let a : m..T = m', 'type m = { type T = Bool } in let a : m..T', 'let x : P..a = 1',
        'let y : m..T = 42', 'type m = (T = Int) in fun (y : m..T)',
        'let m : R; let x : m..T', 'type M = { type T = Int }; let y : M..T',
        'type M = { type T = Int } in\nlet y : M..T', '(true : M..T) == true end in 1',
        'type M = M; let x : M..T } in 1', 'm.x..U', '"..a = true in x"',
    ],
    'test/statics/Test_Statics_Naming.re': 'T..a U..a )..T )..t p..t )..b'.split(),
    'test/statics/Test_Statics_ParameterizedTypes.re': 'A..f )..a )..x )..y'.split(),
    'test/statics/Test_Statics_Properties.re': [')..x'],
    'test/statics/Test_Statics_RecursiveLabels.re': 'T..a T..b )..a S..a )..l'.split(),
    'test/statics/Test_Statics_Settling.re': ['P..a', '(a=String, b=Int)..a'],
    'test/statics/Test_Statics_Tuples.re': ['T..a', 'T..b', '?.._', '(?=Int)..a', '(a=Int).._'],
    'test/statics/Test_Statics_TypeEquality.re': [')..x', ')..y', 'r..x', 'T..x', '"..x"'],
    'test/statics/Test_Statics_TypeFunctions.re': 'P..l )..l P..a P..f'.split(),
    'test/statics/Test_Statics_TypeLoops.re': ')..l A..x x..y A..b A..a )..x A..f )..y'.split(),
    'test/statics/Test_Statics_TypeNames.re': ['S..U', 'R..a'],
    'test/statics/Test_Statics_TypeSites.re': 'S..T P..a S..M..T R..U )..T'.split(),
}


def migrate(text, examples):
    # Locate dots first so overlapping fragments of a chain all see the same source.
    dots = set()
    for example in examples:
        pattern = r'(\.)'.join(map(re.escape, example.split('..')))
        if example[0].isalnum():
            pattern = r'(?<!\w)' + pattern
        if example[-1].isalnum():
            pattern += r'(?!\w)'
        for match in re.finditer(pattern, text):
            dots.update(match.start(i + 1) for i in range(len(match.groups())))
    return ''.join('..' if i in dots else char for i, char in enumerate(text))


if __name__ == '__main__':
    for name, examples in EXAMPLES.items():
        path = Path(name)
        try:
            before = path.read_text(encoding='utf-8')
        except FileNotFoundError:
            print(f'Skipping {path} (absent from this checkout)')
            continue
        after = migrate(before, examples)
        if after != before:
            path.write_text(after, encoding='utf-8')
