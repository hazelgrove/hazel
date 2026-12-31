"""Migrate intentional dynamic annotations in the shipped examples.

Run from the repository root. With an old name argument, rename that type
in the examples instead. The new spelling comes from the language table.
"""
from pathlib import Path
import re
import sys

table = Path("src/language/grammar/BaseAtom.re").read_text()
name = re.search(r'let dynamic_token = "(\w+)"', table)[1]
programs = Path("hazel-programs")
for path in sorted(programs.rglob("*.hz*")):
    if path.parent.name != "b2t2" and path.name not in (
        "tuples.hz", "basic-reference.hz", "22-labeled-tuple-list-conversions.hzt"
    ):
        continue
    text = path.read_text()
    if len(sys.argv) > 1:
        updated = re.sub(r"\b" + re.escape(sys.argv[1]) + r"\b", name, text)
    elif path.name == "tuples.hz":
        updated = re.sub(r"(let (?:with|without)_labels : )\?", r"\1" + name, text)
    elif path.parent.name == "b2t2":
        # Leave Image stubs, expression holes and missing entries in place.
        updated = re.sub(r"(\[|@<|Option\(|: \(?|-> |comparator= |String, )\?", r"\1" + name, text)
        updated = updated.replace("Using ? for the categorical", f"Using {name} for the categorical")
    elif path.name == "22-labeled-tuple-list-conversions.hzt":
        updated = text.replace("?", name).replace("value= )", f"value={name})")
    else:
        continue
    if updated != text:
        path.write_text(updated)
