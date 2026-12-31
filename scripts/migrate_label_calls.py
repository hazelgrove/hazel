"""One-time source migration for Hazel's examples and Reason test strings.

Parse the call and delimiter structure only. Leave other syntax, including
comments and malformed arguments in negative tests, as it was written.
"""
from pathlib import Path
import re

TOKEN = re.compile(r'"(?:\\.|[^"\\])*"|`[^`]*`|#[^#]*#|\w+|\s+|.', re.S)
CLOSE = {'(': ')', '[': ']', '{': '}'}
OPERATIONS = {'select_labels', 'project_labels', 'omit_labels', 'group_by_label'}
LITERAL = re.compile(r'\{\|(.*?)\|\}|"(?:\\.|[^"\\])*"', re.S)


def label(arg):
    # Only plain identifiers in this corpus. Retain e.g. `not there`.
    match = re.fullmatch(r'(\s*⟦?)`([a-zA-Z]\w*)`(⟧?\s*)', arg)
    return ''.join(match.groups()) if match else arg


def call(name, args):
    if name in OPERATIONS and args:
        receiver, *labels = args
        labels = list(map(label, labels))
        if name == 'select_labels':
            prefix = 'fun row -> row' if receiver == '_' else receiver
            return prefix + '.(' + ','.join(labels).lstrip() + ')'
        args = [receiver] + labels
    if name == 'map' and len(args) == 2:
        table, fn = args
        if table.strip() == '_':
            return name + '(' + ','.join(args) + ')'
        if fn.strip().startswith('fun row -> row.('):
            return table + fn.strip()[len('fun row -> row'):]
    return name + '(' + ','.join(args) + ')'


def parse(tokens, i=0, close=None):
    args, pieces = [], []
    while i < len(tokens):
        token = tokens[i]
        i += 1
        if token == close:
            return args + [''.join(pieces)], i
        if token == ',':
            args.append(''.join(pieces))
            pieces = []
        elif token in CLOSE:
            inner, i = parse(tokens, i, CLOSE[token])
            if token == '(' and pieces and pieces[-1] in OPERATIONS | {'map'}:
                pieces.append(call(pieces.pop(), inner))
            else:
                pieces.extend((token, ','.join(inner), CLOSE[token]))
        else:
            pieces.append(token)
    if close:
        raise ValueError('incomplete source fragment')
    return args + [''.join(pieces)], i


def migrate(source):
    try:
        args, _ = parse(TOKEN.findall(source))
    except ValueError:
        return source
    return ','.join(args)


def literal(match):
    if match[1] is not None:
        return '{|' + migrate(match[1]) + '|}'
    return '"' + migrate(match[0][1:-1]) + '"'


def convert(path):
    before = path.read_text()
    if path.suffix == '.re':
        after = LITERAL.sub(literal, before)
    elif path.suffix == '.hzt':
        # Markdown headings aren't Hazel comments.
        after = ''.join(migrate(section) if section.startswith(('code\n', 'solution\n', 'test\n'))
                        else re.sub(r'```hazel\w*\n(.*?)```', lambda m: m[0].replace(m[1], migrate(m[1])), section, flags=re.S)
                        for section in re.split(r'(?<=@)', before))
    else:
        after = migrate(before)
    if before != after:
        print(path)
        path.write_text(after)


if __name__ == '__main__':
    for pattern in ['hazel-programs/**/*.hz', 'hazel-programs/**/*.hzt', 'test/**/*.re']:
        for path in sorted(Path('.').glob(pattern)):
            convert(path)
