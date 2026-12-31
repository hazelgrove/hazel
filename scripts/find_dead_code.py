#!/usr/bin/env python3
"""Find definitions in src/ and test/ that nothing references.

OCaml's warning 32 ("unused value declaration") is per-compilation-unit. A
top-level `let` in a .re file with no accompanying .rei is part of that module's
public interface, so the compiler cannot conclude it is unused -- another module
might call it. Most of src/ now has interfaces, but the same gap applies to
values exported there and to helpers in test/.

This script uses ocaml-index, which dune already builds. Each library's index
records occurrences in its own files keyed by the defining uid. Reading them
together lets a call in one library keep a definition in another alive.

    make dead-code
    make check-dead-code  # also reject missing, invalid and stale marks

THE PREDICATE

    Join a binding's implementation and public uids across all indexes.
    Ignore the declaration in its own interface. A binding is dead if all
    remaining real occurrences lie entirely within its definition.
    For a wrapped qualified name the dump omits whitespace around dots.
    Check the source across both endpoints, ignoring just that whitespace.

The definition site and all self-recursive calls fall inside the span by
construction, so a function whose only callers are itself is correctly reported.
That was the largest blind spot of the text-scanning approach this replaces.

WHAT THIS WILL NOT CATCH

  - Unused variant constructors, record fields, and types. Constructor
    declarations are indexed, but [@deriving] emits ghost occurrences for every
    constructor at the type declaration's span, and the ghost filter discards
    them -- so a constructor matched only by generated code would look unused.
    Detecting these needs a separate, riskier rule. Not attempted.
  - Unused module / module type / exception / external / class bindings.
  - Pattern bindings: `let (a, b) = ...`, `let {x, _} = ...`.
  - Mutually recursive dead groups. `let rec a = ... b ... and b = ... a ...`
    with no external caller: each member's occurrence in the other's span counts
    as a use, so neither is reported. Self-recursive-only functions ARE caught.
  - Anything suppressed below, notably values reached through a
    signature-ascribed module (`module M: Sig = {...}` -- every *Proj.re looks
    like this) or passed to a functor.
  - In files with a .rei or .mli, only explicit exports with a matching
    declaration are checked. Private bindings are left to warning 32.
    A signature include or a group of related signature members can impose
    a contract even if there is no direct call.
  - Exports used only within their own file. A reference outside the
    definition keeps the value live even if its interface entry could go.
  - Whole unused modules or functor results. The search checks individual values.

SUPPRESSION

Suppressed candidates are classified, not dropped; pass --show-suppressed to see
them with their reason. Put [@keep "reason"] on an intentionally unused
implementation binding or [@for_tests] on one referenced only by tests.
The check rejects a mark once the binding no longer fits its category.

The `ppx-name` rule is blunt and will hide a genuinely
dead `pp_foo`. It is also non-negotiable: the index has no record of
ppx-generated call sites at all. RichProbeRegistry.yojson_of_packed_action has
exactly one occurrence in the entire union -- its own definition -- even though
the [@deriving yojson] on ProbeProj.re's `action` type generates a call to it.
Deleting it on that evidence breaks the build.

CAVEATS

  - Both settings modules are indexed. The copies selected by the Makefile
    differ only in a boolean literal, so one build sees all references.
  - Never analyse an `--instrument-with bisect_ppx` build; uid numbering differs.
  - This is a "no recorded reference" tool, not a reachability analysis. Delete,
    then build. The compiler is the oracle.
"""

import argparse
import collections
import json
import os
import re
import subprocess
import sys
from typing import NamedTuple

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
BUILD = os.path.join(REPO, "_build")
DEFAULT = os.path.join(BUILD, "default")

# A uid and its first location can share a line. Location.none (generated
# arguments) has no columns. The related-uids table contains no locations.
UID_RE = re.compile(r"uid: ([^;]+); locs:")
LOC_RE = re.compile(
    r'"((?:[^"\\]|\\.)*)": File "((?:[^"\\]|\\.)*)", '
    r'(?:line (\d+)|lines (\d+)-(\d+)), characters (\d+)-(\d+)'
)
HEADER_RE = re.compile(r"^\d+ uids:$")
NO_LOC_RE = re.compile(r'"[^"]+": File "_none_", line 1;?')
FRAME_RE = re.compile(r"[{}, ]*(?:\d+ approx shapes: [ {},]*)?(?:and shapes for CUS .*)?")

# The identifier must be the first token after a line-initial let / let rec / and.
# refmt puts an attribute after "and" on the same line. OCaml uses
# let[@keep "..."]. The AST reader validates the attribute payload.
BINDER = re.compile(r'^\s*(let|and)(?:\s*\[@(?:keep|for_tests)\b.*\])?\s+(rec\s+)?$')
# ...and be followed by a real `=`, on a later line if refmt wraps the type.
# Rejects signature declarations inside inline module types, e.g.
# `module Exp: { let pat_of_mpat: (~a: int=?) => AST.pat; }`.
BINDS = re.compile(r"(?<![=<>!:+\-*/&|^])=(?![=>?])")
CHAIN = re.compile(r"^(let|type|module|exception|external|and|class)\b")
CLOSER = re.compile(r"^[}\])>;]")

MOD_PLAIN = re.compile(r"^\s*(?:module\s+(?:rec\s+)?|and\s+)([A-Z]\w*)\s*=\s*\{\s*$")
MOD_SIG = re.compile(r"^\s*(?:module\s+(?:rec\s+)?|and\s+)([A-Z]\w*)\s*:")

# Derived from the (pps ...) stanzas across the six library dune files:
# ppx_yojson_conv, ppx_sexp_conv, ppx_deriving.show, ppx_deriving.eq,
# ppx_enumerate, ppx_variants_conv, ppx_deriving_qcheck.
PPX_NAME = re.compile(
    r"^(yojson_of|sexp_of|pp|show|equal|compare|hash_fold|hash|all_of|gen|arb|variants_of)(_|$)"
    r"|_(of_yojson|of_sexp)$"
    r"|^(t_of_sexp|t_of_yojson|of_yojson|to_yojson|all)$"
)
GENSYM = re.compile(r"__\d+_$")  # ppxlib temporaries: arg0__014_, sexp__010_

# INSTRUCTORS.md tells instructors to copy these before registering the copy.
EXERCISE_TEMPLATES = {
    f"src/web/exercises/examples/Blank{kind}Exercise.ml"
    for kind in ("Code", "Derivation", "Theorem")
}

ENTRY_FILES = {"src/CLI/Cli.re", "src/web/Main.re", "src/web/Worker.re"}
# Copied into place by Makefile:29-35; they look orphaned but are not.
ENTRY_GLOB = re.compile(r"^src/web/exercises/settings/(ExerciseSettings|TutorialSettings)")

# src/web/util/dune copies one of these to CoverageHook.re, whose locations name the copy.
COPIED_FILES = {
    "src/web/util/CoverageHook.disabled.re",
    "src/web/util/CoverageHook.enabled.re",
}

# Dune library names identify both their index and their wrapped module uids.
LIBRARIES = {
    "util": "src/util",
    "language": "src/language",
    "haz3lcore": "src/haz3lcore",
    "b2t2": "src/b2t2",
    "docslides": "src/docslides",
    "tutorialslides": "src/tutorialslides",
    "menhirParser": "src/menhirParser",
    "web": "src/web",
    "hazelTests": "test",
}

LIBDIR = {name.lower(): path for name, path in LIBRARIES.items()}

# Source path -> owning index, most specific first. Used for the freshness check.
INDEX_OWNERS = [
    ("src/web/Main.re", "src/web/.main.eobjs/cctx.ocaml-index"),
    ("src/web/Worker.re", "src/web/.worker.eobjs/cctx.ocaml-index"),
    ("src/web/WorkerServer.re", "src/web/.workerServer.objs/cctx.ocaml-index"),
    ("src/CLI/", "src/CLI/.cli.eobjs/cctx.ocaml-index"),
    ("test/haz3ltest.re", "test/.haz3ltest.eobjs/cctx.ocaml-index"),
    ("test/perf_budgets.re", "test/.haz3ltest.eobjs/cctx.ocaml-index"),
    ("test/runner_standin.re", "test/.haz3ltest.eobjs/cctx.ocaml-index"),
] + [
    (path + "/", f"{path}/.{name}.objs/cctx.ocaml-index")
    for name, path in LIBRARIES.items()
]


def die(msg, code=2):
    print(f"find_dead_code: {msg}", file=sys.stderr)
    sys.exit(code)


def find_indexes(profile):
    """Read only targets of the current alias. Old builds can leave other
    indexes under _build/default, including references from deleted clients."""
    try:
        result = subprocess.run(
            ["dune", "rules", "--format=json", "--profile", profile, "@ocaml-index"],
            cwd=REPO, encoding="utf-8", stdout=subprocess.PIPE, check=True,
        )
        return sorted({
            os.path.join(REPO, path)
            for rule in json.loads(result.stdout)
            for path in rule["targets"]["files"]
            if path.startswith("_build/default/") and path.endswith(".ocaml-index")
        })
    except (OSError, subprocess.CalledProcessError, ValueError, KeyError, TypeError) as e:
        die(f"cannot list @ocaml-index targets ({e})")


def check_freshness():
    """Advisory per-library mtime check.

    `dune build @ocaml-index` is the actual freshness guarantee -- this runs by
    default, including via make. This check is a canary for
    the `--no-build` path only, and it is deliberately non-fatal: dune rewrites
    an index only when content changes, so mtime(source) > mtime(index) is
    ambiguous between "the index is stale" and "dune correctly had nothing to
    do" (a `touch`, a git checkout, an editor save that changed nothing). It
    cannot tell those apart, so it warns rather than failing.

    Compare each source against the index that actually owns it. A global
    newest-source-vs-oldest-index check false-alarms, because `make dev` runs
    setup-instructor, which rewrites the settings files after src/util's index
    was built.
    """
    stale = []
    for top in ("src", "test"):
        for root, _dirs, files in os.walk(os.path.join(REPO, top)):
            for fn in files:
                if not fn.endswith((".re", ".rei", ".ml", ".mli")):
                    continue
                path = os.path.join(root, fn)
                rel = os.path.relpath(path, REPO)
                idx = next((i for p, i in INDEX_OWNERS if rel.startswith(p)), None)
                if idx is None:
                    continue
                idx_path = os.path.join(DEFAULT, idx)
                if not os.path.isfile(idx_path):
                    continue
                if os.path.getmtime(path) > os.path.getmtime(idx_path):
                    stale.append(rel)
    if stale:
        print(
            f"find_dead_code: warning: {len(stale)} source file(s) are newer than "
            f"their index. If you edited them, run "
            f"`dune build @ocaml-index --profile dev` first; if you only touched "
            f"them, ignore this.",
            file=sys.stderr,
        )
        for rel in sorted(stale)[:10]:
            print(f"  {rel}", file=sys.stderr)
        if len(stale) > 10:
            print(f"  ... and {len(stale) - 10} more", file=sys.stderr)


class Occurrence(NamedTuple):
    path: str
    line: int
    start: int
    end_line: int
    end: int
    name: str


def load_occurrences(indexes):
    """uid -> set of occurrences, with byte columns on their respective lines."""
    occ = collections.defaultdict(set)
    related = collections.defaultdict(set)
    for idx in indexes:
        try:
            proc = subprocess.run(
                ["ocaml-index", "dump", idx],
                capture_output=True,
                encoding="utf-8",
                check=True,
            )
        except FileNotFoundError:
            die("ocaml-index not found on PATH (it is a declared dep in dune-project)")
        except (UnicodeError, OSError) as e:
            die(f"cannot read ocaml-index dump for {idx}: {e}")
        except subprocess.CalledProcessError as e:
            die(f"ocaml-index dump failed on {idx}: {(e.stderr or str(e)).strip()}")

        lines = proc.stdout.split("\n")
        if not lines or not HEADER_RE.match(lines[0].strip()):
            die(
                f"ocaml-index dump format changed: {idx} does not start with "
                f"'N uids:' (got {lines[0][:60]!r})"
            )
        expected = int(lines[0].split()[0])
        has_relations = False
        records = locations = 0
        cur = None
        for n, ln in enumerate(lines[1:], 2):
            ln = ln.strip()
            if ln.startswith("and related uids:"):
                if not proc.stdout.rstrip().endswith("}"):
                    die(f"truncated ocaml-index dump: {idx}")
                for group in re.findall(r"\(([^()]*)\)", " ".join(lines[n - 1:])):
                    has_relations = True
                    uids = set(group.split())
                    for uid in uids:
                        related[uid].update(uids - {uid})
                break
            m = UID_RE.search(ln)
            if m and FRAME_RE.fullmatch(ln[:m.start()]):
                records += 1
                cur = m.group(1).strip()
                ln = ln[m.end():].lstrip()
            # A valid uid must not mask an unrecognised location on its line.
            while cur is not None and (lm := LOC_RE.match(ln)):
                name, path, line, first, last, a, b = lm.groups()
                locations += 1
                occ[cur].add(
                    Occurrence(path, int(line or first), int(a), int(line or last), int(b), name)
                )
                ln = ln[lm.end():].lstrip(" ;")
            if ln and not FRAME_RE.fullmatch(ln) and not NO_LOC_RE.fullmatch(ln):
                die(f"ocaml-index dump format changed: {idx}:{n}: {ln[:100]}")

        else:
            die(f"incomplete ocaml-index dump: {idx} has no related-uids table")
        if records != expected or (not locations and (expected or not has_relations)):
            die(f"unreadable ocaml-index dump: {idx} has {records}/{expected} uids "
                f"and {locations} locations")

    # Only join an isolated implementation/interface pair. A client index
    # can separately relate either end to a required signature, for example
    # when the client passes the module to a functor.
    for impl, partners in related.items():
        if impl not in occ or impl.startswith("[intf]") or len(partners) != 1:
            continue
        (public,) = partners
        unit = impl.split(".")[0]
        if public.startswith(f"[intf]{unit}.") and related[public] == {impl}:
            occ[impl].update(occ.get(public, ()))
    return occ


def build_module_map():
    """Module basename -> candidate source paths.

    Restricted to src/ and test/ on purpose. Including .claude/worktrees/ (four
    complete repo copies) made ~12,700 uids unresolvable, silently hiding all
    test-side usage.
    """
    by_mod = collections.defaultdict(list)
    for top in ("src", "test"):
        for root, _dirs, files in os.walk(os.path.join(REPO, top)):
            for fn in files:
                if fn.endswith((".re", ".ml")):
                    rel = os.path.relpath(os.path.join(root, fn), REPO)
                    mod = fn.rsplit(".", 1)[0]
                    by_mod[mod[0].upper() + mod[1:]].append(rel)
    return by_mod


# A module packed as a first-class value, or aliased under another name, has a
# contract this tool cannot see: the signature it is checked against lives at
# the use site. `(module WorkerMessagingSection)` makes every member of that
# FILE required by DebugSection.S; `module Input = Input;` inside an
# `Attr.Hooks.Make({...})` argument makes every member of Input required by the
# hook's module type. Both produced build breaks before this rule existed.
# The alias form must be INDENTED to count: a nested `module Input = Input;`
# is a functor/structure argument, whereas a column-0 one is an ordinary
# re-export. Util.re alone has 42 of the latter, and counting those would
# suppress every definition in src/util.
FIRST_CLASS = re.compile(r"\(module\s+([A-Z]\w*)")
MOD_ALIAS = re.compile(r"^\s+module\s+[A-Z]\w*\s*=\s*([A-Z]\w*)\s*;")


class Analyzer:
    def __init__(self, occ, by_mod):
        self.occ = occ
        self.by_mod = by_mod
        self._src = {}
        self._contracted = None
        self._literals = {}
        self.marked_files = set()
        self.counts = collections.Counter()

    def contracted_modules(self):
        """Module names whose members are required by an off-site signature."""
        if self._contracted is None:
            names = set()
            for top in ("src", "test"):
                for root, _dirs, files in os.walk(os.path.join(REPO, top)):
                    for fn in files:
                        if not fn.endswith((".re", ".rei", ".ml", ".mli")):
                            continue
                        with open(os.path.join(root, fn), encoding="latin-1") as f:
                            text = f.read()
                            if re.search(r"\[@+\s*(keep|for_tests)\b", text):
                                self.marked_files.add(os.path.relpath(f.name, REPO))
                            for ln in text.splitlines():
                                names.update(FIRST_CLASS.findall(ln))
                                m = MOD_ALIAS.match(ln)
                                if m:
                                    names.add(m.group(1))
            self._contracted = names
        return self._contracted

    def src(self, path):
        """Source lines, read as latin-1.

        ocaml-index columns are BYTE offsets. Decoding as UTF-8 shifts every
        column past a multibyte character -- Node.text("·") in TextAreaProj.re
        was enough to produce false positives.
        """
        if path not in self._src:
            self._src[path] = None
            for base in (REPO, DEFAULT):
                fp = os.path.join(base, path)
                if os.path.isfile(fp):
                    with open(fp, encoding="latin-1") as f:
                        self._src[path] = f.read().split("\n")
                    break
        return self._src[path]

    def literal_lines(self, path):
        """Line numbers (1-based) whose content sits inside a multi-line
        `{|...|}` / `{id|...|id}` string literal, excluding the opening line.

        Indentation means nothing inside a quoted-string extension, and this
        repo's tests embed whole Hazel programs at column 0. Treating those as
        dedented terminators truncated a definition mid-literal and produced a
        syntax error in Test_Coverage.re.
        """
        if path not in self._literals:
            lines = self.src(path)
            inside = set()
            delim = None
            for n, line in enumerate(lines or [], start=1):
                if delim is None:
                    m = re.search(r"\{([a-z_]*)\|", line)
                    if m and ("|" + m.group(1) + "}") not in line[m.end():]:
                        delim = "|" + m.group(1) + "}"
                else:
                    inside.add(n)
                    if delim in line:
                        delim = None
            self._literals[path] = inside
        return self._literals[path]

    def interface(self, path):
        stem = path.rsplit(".", 1)[0]
        for ext in (".rei", ".mli"):
            if self.src(stem + ext) is not None:
                return stem + ext
        return None

    def deffile(self, uid):
        parts = uid.split(".")[0].split("__")
        mod = parts[-1]
        lib = parts[0].lower() if len(parts) > 1 else None
        if len(parts) >= 3 and parts[0] == "Dune":  # Dune__exe__Cli
            lib = None
        cands = self.by_mod.get(mod, [])
        if len(cands) == 1:
            return cands[0]
        if not cands:
            return None
        # Some basenames are in several libraries, such as Id, Sort and Slides.
        if lib in LIBDIR:
            scoped = [p for p in cands if p.startswith(LIBDIR[lib] + "/")]
            if len(scoped) == 1:
                return scoped[0]
        return None

    def is_real(self, o):
        """Reject ghost locations: ppx-generated definitions point at the
        [@deriving] type declaration, whose span is far longer than the name.
        Unreadable files fail safe -- an occurrence we cannot check counts as a
        use."""
        lines = self.src(o.path)
        if lines is None:
            return True
        if not 1 <= o.line <= o.end_line <= len(lines):
            return False
        if o.start > len(lines[o.line - 1]) or o.end > len(lines[o.end_line - 1]):
            return False
        if o.line == o.end_line:
            text = lines[o.line - 1][o.start:o.end]
        else:
            # ocaml-index prints a wrapped qualified name as "Module.member".
            # A wider span (typically generated by a ppx) still has to match.
            parts = lines[o.line - 1:o.end_line]
            parts[0] = parts[0][o.start:]
            parts[-1] = parts[-1][:o.end]
            text = re.sub(r"\s*\.\s*", ".", "\n".join(parts))
        return text == o.name.encode("utf-8").decode("latin-1")

    @staticmethod
    def indent(s):
        return len(s) - len(s.lstrip())

    def span(self, path, defline):
        """Indentation-delimited. Exact for refmt output, which every build
        target enforces via `@src/fmt --auto-promote`.

        A dedented line that opens with a closing delimiter still belongs to
        the definition: Reason puts the `};` of a braced body back at the
        binding's own indent, so a naive indent<=k rule stops one line short
        and would leave a dangling closer behind. Require indent == k for that
        exemption -- a closer at a *lower* indent belongs to an enclosing
        module, and following it would swallow everything after it.
        """
        lines = self.src(path)
        literals = self.literal_lines(path)
        k = self.indent(lines[defline - 1])
        for i in range(defline, len(lines)):
            if not lines[i].strip() or (i + 1) in literals:
                continue
            ind = self.indent(lines[i])
            if ind <= k:
                if ind == k and CLOSER.match(lines[i].lstrip()):
                    continue
                return (defline, i)
        return (defline, len(lines))

    def chain_head(self, path, defline):
        """For an `and` binding, the head keyword of its chain. Distinguishes
        `type a = ... and b = ...` (reject) from `let rec f = ... and g = ...`
        (accept)."""
        lines = self.src(path)
        k = self.indent(lines[defline - 1])
        for i in range(defline - 2, -1, -1):
            s = lines[i]
            if not s.strip() or self.indent(s) > k:
                continue
            if self.indent(s) < k:
                return "?"
            m = CHAIN.match(s.lstrip())
            if not m or m.group(1) == "and":
                continue
            return m.group(1)
        return "?"

    def openers(self, path, defline):
        """Innermost-first, the lines opening each enclosing block."""
        lines = self.src(path)
        k = self.indent(lines[defline - 1])
        out = []
        for i in range(defline - 2, -1, -1):
            s = lines[i]
            if not s.strip():
                continue
            if self.indent(s) < k:
                out.append(s)
                k = self.indent(s)
                if k == 0:
                    break
        return out

    def scope_of(self, path, defline, defindent):
        if defindent == 0:
            return "toplevel", []
        mods = []
        for s in self.openers(path, defline):
            m = MOD_PLAIN.match(s)
            if m:
                mods.insert(0, m.group(1))
                continue
            if MOD_SIG.match(s):
                return "sig-module", mods
            if re.search(r"\(\s*\{?\s*$", s) or "({" in s:
                return "functor-or-call", mods
            return "expression", mods
        return "module", mods

    def run(self):
        indexed_files = set()
        contracted = self.contracted_modules()
        rows = []
        skipped = collections.Counter()
        for uid, occs in self.occ.items():
            path = self.deffile(uid)
            if path is None:
                skipped["external/unmapped"] += 1
                continue
            lines = self.src(path)
            if not path.endswith((".re", ".ml")) or lines is None:
                skipped["no-impl-source"] += 1
                continue
            cands = []
            for o in occs:
                if o.path != path:
                    continue
                # A client can mention the uid even when its owner is missing.
                indexed_files.add(path)
                if o.line != o.end_line or not self.is_real(o):
                    continue
                line = lines[o.line - 1]
                m = BINDER.match(line[:o.start])
                if not m:
                    continue
                if o.name[:1].isupper():  # `and Exp: {...}` in a module rec chain
                    continue
                if m.group(1) == "and" and self.chain_head(path, o.line) != "let":
                    continue
                _, last = self.span(path, o.line)
                if BINDS.search(line[o.end:]) or any(
                    BINDS.search(lines[i]) for i in range(o.line, last)
                ):
                    cands.append((o, last))
            if not cands:
                skipped["not-a-let-binding"] += 1
                continue

            d, hi = min(cands, key=lambda pair: (pair[0].line, pair[0].start))
            name = d.name
            lo = d.line
            interface = self.interface(path)
            declarations = {
                o for o in occs
                if o.path == interface and o.name == name and self.is_real(o)
                and re.fullmatch(r"\s*(let|val)\s+", self.src(interface)[o.line - 1][:o.start])
            }
            self.counts[path.split("/")[0]] += 1
            if declarations:
                self.counts["exports"] += 1
            uses = [
                o
                for o in occs
                if o not in declarations
                and not (o.path == path and lo <= o.line <= o.end_line <= hi)
                and self.is_real(o)
            ]
            in_test = [o for o in uses if o.path.startswith("test/")]
            if len(in_test) != len(uses):
                continue
            area = "test" if path.startswith("test/") else "src"
            if area == "test" and uses:
                continue
            kind = "DEAD" if not uses else "TEST-ONLY"

            defindent = self.indent(lines[d.line - 1])
            scope, mods = self.scope_of(path, d.line, defindent)
            qual = ".".join(mods + [name])
            sup = []
            if path in ENTRY_FILES or ENTRY_GLOB.match(path):
                sup.append("entry-point")
            if path in EXERCISE_TEMPLATES and name == "exercise":
                sup.append("exercise-template")
            if interface and not declarations:
                sup.append("private-or-contract")
            filemod = os.path.basename(path).rsplit(".", 1)[0]
            filemod = filemod[0].upper() + filemod[1:]
            if contracted & set(mods + [filemod]):
                sup.append("contracted-module")
            if PPX_NAME.search(name):
                sup.append("ppx-name")
            if GENSYM.search(name) or name.startswith("_"):
                sup.append("gensym")
            if scope in ("sig-module", "functor-or-call", "expression"):
                sup.append("scope:" + scope)

            rows.append(
                dict(
                    uid=uid,
                    file=path,
                    line=d.line,
                    name=name,
                    qual=qual,
                    kind=kind,
                    area=area,
                    loc=hi - lo + 1,
                    span=[lo, hi],
                    scope=scope,
                    sup=sup,
                    n_occurrences=len(occs - declarations),
                    n_test_uses=len(in_test),
                )
            )
        self.check_files(indexed_files)
        rows.sort(key=lambda r: (r["file"], r["line"], r["qual"], r["uid"]))
        return rows, skipped

    def check_files(self, indexed_files):
        """Each source file with a let must be in an index under its own path. A
        library's missing index, or a basename that deffile cannot tell apart, would
        otherwise leave its definitions unchecked."""
        missing = sorted(
            path
            for paths in self.by_mod.values()
            for path in paths
            if path not in indexed_files
            and path not in COPIED_FILES
            and any(re.match(r"\s*let\b", line) for line in self.src(path) or [])
        )
        if missing:
            die(f"{len(missing)} source file(s) are in no index, so they were not checked: "
                f"{', '.join(missing[:10])}. Rebuild @ocaml-index. If a basename is in "
                "several libraries, add the library to LIBRARIES.")


def check_coverage(counts):
    # Count real bindings before filtering by use. A clean report may have
    # zero findings. Floors are just under half the initial 16959/13155/4315.
    for group, minimum in (("src", 8000), ("test", 6000), ("exports", 2000)):
        if counts[group] < minimum:
            die(f"ocaml-index found too few {group} bindings "
                f"({counts[group]}, expected at least {minimum}). "
                "Rebuild @ocaml-index and check the dump format.")


def read_marks(paths):
    try:
        result = subprocess.run(
            [os.path.join(DEFAULT, "scripts/dead_code_marks.exe"), *sorted(paths)],
            cwd=REPO, encoding="utf-8", stdout=subprocess.PIPE, check=True,
        )
    except (OSError, subprocess.CalledProcessError) as e:
        die(f"could not read definition attributes ({e}). Run make check-dead-code.")
    for line in result.stdout.splitlines():
        file, number, name, mark = line.split("\t")
        yield file, int(number), name, mark


def apply_marks(rows, marks, *, check=False):
    """Match the exact binding, even if another module defines the same name."""
    candidates = {(r["file"], r["line"], r["name"]): r for r in rows if not r["sup"]}
    errors = []
    seen = set()
    for path, line, name, mark in marks:
        key = path, line, name
        row = candidates.pop(key, None)
        where = f"{path}:{line} {row['qual'] if row else name}"
        if key in seen:
            errors.append(f"{where}: use only one mark.")
            continue
        seen.add(key)
        if mark == "misplaced":
            errors.append(f"{where}: put the mark on a named let in the implementation.")
        elif mark == "pr_keep":
            errors.append(f"{where}: a pull request cannot justify [@keep]. "
                          "Remove the mark and remove the definition if unused. "
                          "The pull request that needs it can restore it from Git.")
        elif mark == "bad_keep":
            errors.append(f'{where}: give a nonempty reason, e.g. [@keep "for manual debugging"].')
        elif mark == "bad_for_tests":
            errors.append(f"{where}: use [@for_tests] without a payload.")
        elif not row:
            errors.append(f"{where}: remove [@{mark}]. This binding is used or outside the check.")
        elif mark == ("keep" if row["kind"] == "DEAD" else "for_tests"):
            row["sup"].append(mark)
        elif row["kind"] == "TEST-ONLY":
            errors.append(f"{where}: only tests use this. Replace [@keep] with [@for_tests].")
        else:
            errors.append(f"{where}: no test uses this. Remove the definition or replace "
                          '[@for_tests] with [@keep "reason"].')

    if check:
        errors.extend(unmarked(candidates.values()))
    return errors


def unmarked(rows):
    errors = []
    for row in rows:
        where = f'{row["file"]}:{row["line"]} {row["qual"]}'
        if row["kind"] == "TEST-ONLY":
            errors.append(f"{where}: only tests use this. Remove it or mark it [@for_tests].")
        else:
            errors.append(f'{where}: unused. Remove it or explain why it stays, '
                          'e.g. [@keep "for manual debugging"].')
    return errors


def sections(rows, include_tests):
    kept = [r for r in rows if not r["sup"]]
    out = [
        ("DEAD IN src/", [r for r in kept if r["area"] == "src" and r["kind"] == "DEAD"]),
        ("USED ONLY BY test/", [r for r in kept if r["kind"] == "TEST-ONLY"]),
    ]
    if include_tests:
        out.append(
            ("DEAD IN test/", [r for r in kept if r["area"] == "test"]),
        )
    return [(t, sorted(rs, key=lambda r: -r["loc"])) for t, rs in out]


def fmt_text(rows, include_tests, show_suppressed):
    lines = []
    for title, rs in sections(rows, include_tests):
        total = sum(r["loc"] for r in rs)
        lines.append(f"\n{title}  ({len(rs)} definitions, ~{total} LOC)")
        if not rs:
            lines.append("  (none)")
        for r in rs:
            where = f"{r['file']}:{r['line']}"
            note = (
                f"{r['n_test_uses']} test refs, 0 src refs"
                if r["kind"] == "TEST-ONLY"
                else f"{r['n_occurrences']} idx occ, all inside "
                f"{r['span'][0]}-{r['span'][1]}"
            )
            lines.append(f"  {where:<62} {r['qual']:<34} ~{r['loc']:>4} LOC  ({note})")
    sup = [r for r in rows if r["sup"]]
    by = collections.Counter(x for r in sup for x in r["sup"])
    lines.append(
        f"\nSUPPRESSED  {len(sup)}  ("
        + ", ".join(f"{k} {v}" for k, v in by.most_common())
        + ")"
    )
    if show_suppressed:
        for r in sorted(sup, key=lambda r: -r["loc"]):
            lines.append(
                f"  {r['file']}:{r['line']:<6} {r['qual']:<40} "
                f"~{r['loc']:>4} LOC  [{', '.join(r['sup'])}]"
            )
    else:
        lines.append("  (--show-suppressed to list them)")
    return "\n".join(lines)


def fmt_markdown(rows, include_tests):
    out = []
    for title, rs in sections(rows, include_tests):
        total = sum(r["loc"] for r in rs)
        out.append(f"\n### {title} — {len(rs)} definitions, ~{total} LOC\n")
        if not rs:
            out.append("_none_\n")
            continue
        out.append("| Location | Definition | LOC |")
        out.append("|---|---|--:|")
        for r in rs[:40]:
            out.append(f"| `{r['file']}:{r['line']}` | `{r['qual']}` | {r['loc']} |")
        if len(rs) > 40:
            out.append(f"| _… and {len(rs) - 40} more_ | | |")
    sup = [r for r in rows if r["sup"]]
    by = collections.Counter(x for r in sup for x in r["sup"])
    out.append(
        "\n_Suppressed "
        + str(len(sup))
        + ": "
        + ", ".join(f"{k} {v}" for k, v in by.most_common())
        + "._"
    )
    return "\n".join(out)


def main():
    ap = argparse.ArgumentParser(
        description="Find definitions nothing references, via ocaml-index.",
        formatter_class=argparse.RawDescriptionHelpFormatter,
        epilog="""An unreferenced name can still be required by a functor, an include,
a ppx such as [@deriving], or code emitted as text.
Use --show-suppressed to inspect exclusions, including intentional marks
and the blank exercise templates. See the module docstring for details.""",
    )
    ap.add_argument(
        "--no-build",
        action="store_true",
        help="reuse the indexes and mark reader already built by dune",
    )
    ap.add_argument("--format", choices=("text", "json", "markdown"), default="text")
    ap.add_argument("--show-suppressed", action="store_true")
    ap.add_argument(
        "--include-tests", action="store_true", help="also report dead code in test/"
    )
    ap.add_argument(
        "--check",
        action="store_true",
        help="fail on unmarked values, stale marks or invalid attributes",
    )
    args = ap.parse_args()

    profile = "release" if args.check else "dev"
    if not args.no_build:
        subprocess.run(
            ["dune", "build", "@ocaml-index", "scripts/dead_code_marks.exe", "--profile", profile],
            cwd=REPO,
            check=True,
        )

    indexes = find_indexes(profile)
    if not indexes:
        die("no .ocaml-index files under _build/; run `dune build @ocaml-index`")
    if args.no_build and not args.check:
        check_freshness()

    analyzer = Analyzer(load_occurrences(indexes), build_module_map())
    rows, skipped = analyzer.run()
    check_coverage(analyzer.counts)
    errors = apply_marks(rows, read_marks(analyzer.marked_files), check=args.check)
    if args.check:
        if errors:
            die("\n".join(sorted(errors)) +
                "\nEdit the implementation, then rerun make check-dead-code "
                "(see CONTRIBUTING.md).", 1)
        print(f"Checked {analyzer.counts['src']} source and {analyzer.counts['test']} test "
              f"bindings including {analyzer.counts['exports']} explicit exports.")
        return
    for error in errors:
        print(error, file=sys.stderr)

    if args.format == "json":
        json.dump(rows, sys.stdout, indent=1)
        print()
    elif args.format == "markdown":
        print(fmt_markdown(rows, args.include_tests))
    else:
        print(fmt_text(rows, args.include_tests, args.show_suppressed))
        print(f"\nskipped uids: {dict(skipped)}", file=sys.stderr)


if __name__ == "__main__":
    main()
