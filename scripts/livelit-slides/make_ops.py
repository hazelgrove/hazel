#!/usr/bin/env python3
"""(^ticket(998)) A drawing module of Gnome world's (hazeljs-examples world/draw, its writes of numbered canvas calls into a
buffer, as actions) made pure, for a livelit's view on #3010, which has no actions: the buffer becomes the list of numbers
written so far, newest first, which each drawing function takes and returns.

  python3 make_ops.py <World draw module, e.g. Gnome> > Gnome.ops.hz

Every drawing function already takes the buffer as its first argument and every action is sequenced as
`let _ <- f(buf, ...) in rest`, so `let _ <- ` becomes `let buf = ` (the rest sees the list with f's numbers on it),
`pure(())` becomes `buf`, the writers w1 ... w8 and wp cons their numbers on, and the types follow: Floats32 is [Float],
Ints32 (the write position, no longer needed) a Float, Act(()) [Float]. The caller reverses the list once."""
import os, re, sys
SRC = os.path.expanduser("~/hazeljs-examples-ports/world/draw")
name = sys.argv[1]
s = open(os.path.join(SRC, f"{name}.hz")).read()

# the writers: one tuple binding, as the module has it (a module's top-level lets nest, and Chrome's stack holds about 70)
m = re.search(r"let \(w1, w2, w3, w5, w6, w7, w8, wp, neg\) :.*?\(fun x -> use Float in 0 - x\)\);\n", s, re.S)
if not m: sys.exit("no writers' tuple in " + name)
def cons(args): return " :: ".join(reversed(args)) + " :: buf"
names = {"w1": ["a"], "w2": ["a", "b"], "w3": ["a", "b", "c"], "w5": list("abcde"), "w6": list("abcdef"), "w7": list("abcdefg"), "w8": list("abcdefgh")}
tys = []; bodies = []
for w in ("w1", "w2", "w3", "w5", "w6", "w7", "w8"):
    a = names[w]
    tys.append("([Float], Float, " + ", ".join(["Float"] * len(a)) + ") -> [Float]")
    bodies.append(f"(fun (buf, at, {', '.join(a)}) -> {cons(a)})")
tys.append("([Float], Float, Float) -> [Float]"); bodies.append("(fun (buf, at, x) -> 0. :: x :: buf)")
tys.append("Float -> Float"); bodies.append("(fun x -> use Float in 0 - x)")
writers = ("# the writers, pure (^ticket(998), make_ops.py): each conses its numbers onto the list written so far, newest first; a number as a pair, itself and 0 #\n"
           "let (w1, w2, w3, w5, w6, w7, w8, wp, neg) : (" + ", ".join(tys) + ") =\n  (" + ",\n   ".join(bodies) + ");\n")
s = s[:m.start()] + writers + s[m.end():]
# the rest, word for word
s = s.replace("Floats32", "[Float]").replace("Ints32", "Float").replace("Act(())", "[Float]")
s = s.replace("let _ <- ", "let buf = ").replace("pure(())", "buf")
# each tuple binding of helpers split into one typed definition each: the editor's statics on a 40-line slice of the
# gnome took 19 s with them bundled (its pieces' types a tuple of 14 function types at every use)
def split_top(t):
    out, depth, cur, i = [], 0, "", 0
    while i < len(t):
        ch = t[i]
        if ch in "([": depth += 1
        elif ch in ")]": depth -= 1
        elif ch == "-" and t[i:i+2] == "->": cur += "->"; i += 2; continue
        if ch == "," and depth == 0: out.append(cur.strip()); cur = ""
        else: cur += ch
        i += 1
    if cur.strip(): out.append(cur.strip())
    return out
def outer(t, start):
    # the text inside the parenthesis at start, and the index after its close
    depth = 0
    for j in range(start, len(t)):
        if t[j] == "(": depth += 1
        elif t[j] == ")":
            depth -= 1
            if depth == 0: return t[start + 1:j], j + 1
    raise ValueError("unbalanced")
out, i = "", 0
while True:
    k = s.find("\nlet (", i)
    if k < 0: out += s[i:]; break
    k += 1
    out += s[i:k]
    names_txt, j = outer(s, k + 4)
    names = [n.strip() for n in names_txt.split(",")]
    assert s[j:j+3] == " : ", s[j:j+20]
    tys_txt, j2 = outer(s, j + 3)
    assert s[j2:j2+3] == " =\n" or s[j2:j2+3] == " = ", repr(s[j2:j2+6])
    j3 = s.index("(", j2)
    bodies_txt, j4 = outer(s, j3)
    assert s[j4] == ";", repr(s[j4:j4+5])
    tys, bodies = split_top(tys_txt), split_top(bodies_txt)
    assert len(tys) == len(names) == len(bodies), (names, len(tys), len(bodies))
    for n, t, b in zip(names, tys, bodies):
        b = b.strip()
        if b.startswith("(") and b.endswith(")"): b = b[1:-1]
        out += f"let {n} : {t} = {b};\n"
    i = j4 + 2
s = out
left = [t for t in ("<-", ":=", "Act(", "Floats32", "Ints32") if t in s]
if left: sys.stderr.write(f"{name}: still has {left}\n")
print(s)
