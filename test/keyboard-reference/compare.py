"""Rows for inspection, with no assumption about which application to follow."""

import argparse
import gzip
import json
import sys
from pathlib import Path

here = Path(__file__).resolve().parent
parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("action", choices=("show", "extract", "join"))
parser.add_argument("directory", type=Path, nargs="?")
args = parser.parse_args()
d = args.directory


def write(name, data):
    (d / name).write_text(json.dumps(data, ensure_ascii=False) + "\n", encoding="utf-8")


def read(name):
    return json.loads((d / name).read_text(encoding="utf-8"))


if args.action == "join":
    cases = read("cases.json")
    appkit = read("field.json")
    chrome = read("textarea.json")
    dev = read("dev.json")
    branch = read("branch.json")
    assert len(cases) == len(dev) == len(branch) == len(chrome["rows"])
    assert [r[0] for r in appkit] == cases[:len(appkit)]
    assert [[r["input"], *r["keys"]] for r in chrome["rows"]] == cases
    print(json.dumps(dict(cases=cases, appkit=appkit, chrome=chrome, dev=dev,
                          branch=branch), ensure_ascii=False, separators=(",", ":")))
    sys.exit()

with gzip.open(here / "results.json.gz", "rt", encoding="utf-8") as f:
    data = json.load(f)
cases = data["cases"]
if args.action == "extract":
    d.mkdir(parents=True, exist_ok=True)
    write("cases.json", cases)
    write("native.json", [c for c, _, _ in data["appkit"]])
    write("probe.json", [dict(sys="Mac", input=c[0], keys=c[1:]) for c in cases])
    for col, name in (("appkit", "field"), ("chrome", "textarea"),
                      ("dev", "dev"), ("branch", "branch")):
        write(name + ".json", data[col])
else:
    print("input\tkeys\tAppKit\tChromium\tdev\tbranch")
    for i, (case, row) in enumerate(zip(cases, data["chrome"]["rows"])):
        native = data["appkit"][i][1] if i < len(data["appkit"]) else None
        print(*(json.dumps(x, ensure_ascii=False) for x in (
            case[0], case[1:], native, row["output"], data["dev"][i][2],
            data["branch"][i][2])), sep="\t")
