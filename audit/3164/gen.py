# Writes wide labeled tuples whose entries are in the reverse of the expected order.
import sys, os
out = sys.argv[1]
for n in [125, 250, 500, 1000, 2000]:
    ty = "(" + ", ".join(f"l{i}=Int" for i in range(n)) + ", Int)"
    val = "(" + ", ".join(f"l{i}={i}" for i in reversed(range(n))) + f", {n})"
    pat = "(" + ", ".join(f"l{i}=x{i}" for i in reversed(range(n))) + ", u)"
    progs = {
        "value": f"let t : {ty} = {val} in t.l0 + t.l{n-1}\n",
        "pattern": f"let {pat} : {ty} = ({', '.join(f'l{i}={i}' for i in range(n))}, {n}) in x0 + x{n-1} + u\n",
        "function": f"let f : {ty} -> Int = fun t -> t.l0 + t.l{n-1} in f({val})\n",
    }
    for k, v in progs.items():
        open(os.path.join(out, f"{k}-{n}.hz"), "w").write(v)
