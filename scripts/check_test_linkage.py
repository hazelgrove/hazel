#!/usr/bin/env python3
"""Fail if a module under test/ is not reachable from the test runner.

test/dune builds every .re file under test/ (include_subdirs unqualified), but
dune links into haz3ltest.bc.js only the modules the entry point depends on,
transitively. A test file nobody references therefore still compiles -- type
errors and all -- yet its tests never run, and nothing says so (issue #2329).

This walks the references from haz3ltest.re, the way the linker does, and
reports every module it never reaches. A reference is the module's name as a
token outside comments (/* */ and //) and string literals, which is what
ocamldep counts too.

Run by the runtest and test-quick aliases (see test/dune), with test/ as the
working directory; or by hand: python3 scripts/check_test_linkage.py test
"""
import os, re, sys

ENTRY = 'haz3ltest'

# Block comments, char literals (so '"' opens no string), the two string
# syntaxes ("..." with escapes, and {id|...|id}), then // line comments. The
# line comment goes last so a "//" inside a string stays part of the string.
NON_CODE = re.compile(
    r'/\*.*?\*/'
    r"|'(?:\\.|[^'\\])'"
    r'|"(?:\\.|[^"\\])*"'
    r'|\{([a-z_]*)\|.*?\|\1\}'
    r'|//[^\n]*',
    re.DOTALL,
)
MODULE_TOKEN = re.compile(r'\b[A-Z][A-Za-z0-9_\']*\b')


def modules(root):
    found = {}
    for dirpath, _, files in os.walk(root):
        for f in files:
            if f.endswith('.re'):
                path = os.path.join(dirpath, f)
                if f[:-3] in found:
                    # dune's include_subdirs unqualified rejects these too,
                    # but a silent overwrite would hide a module from us.
                    raise SystemExit(
                        f'Duplicate test module {f[:-3]}: '
                        f'{found[f[:-3]]} and {path}'
                    )
                found[f[:-3]] = path
    return found


def references(path, names):
    with open(path, encoding='utf-8') as f:
        code = NON_CODE.sub(' ', f.read())
    return set(MODULE_TOKEN.findall(code)) & names


def unlinked_modules(root):
    paths = modules(root)
    names = set(paths)
    reached, todo = {ENTRY}, [ENTRY]
    while todo:
        for m in references(paths[todo.pop()], names) - reached:
            reached.add(m)
            todo.append(m)
    return sorted(os.path.relpath(paths[m], root) for m in names - reached)


def main(root):
    unlinked = unlinked_modules(root)
    if unlinked:
        print(
            f'These test modules are not reachable from {ENTRY}.re, so they '
            'are compiled but never run:',
            file=sys.stderr,
        )
        for p in unlinked:
            print(f'  {p}', file=sys.stderr)
        print(
            f'Reference each one from {ENTRY}.re, or from a module it reaches, '
            f'by name (e.g. add Test_Foo.tests to the suite list in {ENTRY}.re), '
            'or delete it.',
            file=sys.stderr,
        )
        return 1
    return 0


if __name__ == '__main__':
    sys.exit(main(sys.argv[1] if len(sys.argv) > 1 else '.'))
