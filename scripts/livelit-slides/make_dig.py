#!/usr/bin/env python3
"""(^ticket(998)) The Gnome Dig slide, step one: a livelit that draws Gnome world's gnome (its Hazel drawing, made pure by
make_ops.py) on a <hazel-canvas>, walking, each animation frame. python3 make_dig.py <out.hz>"""
import os, re, sys, subprocess
HERE = os.path.dirname(os.path.abspath(__file__))
PRE = os.path.expanduser("~/hazeljs-examples-ports/world/draw/preamble.hz")
types = [l for l in open(PRE).read().split("\n") if l.startswith("type GnomeArgs ") or l.startswith("type Look ")]
gnome = subprocess.run([sys.executable, os.path.join(HERE, "make_ops.py"), "Gnome"], capture_output=True, text=True, check=True).stdout
gnome = gnome.rstrip()
if not gnome.endswith(";"): gnome += ";"   # (its last definition ends the module there; here more members follow)
def indent(t): return "\n".join(("  " + l) if l.strip() else l for l in t.rstrip().split("\n"))
head = '''# Gnome Dig, step one (^ticket(998)): Gnome world's gnome, drawn by its #
# own Hazel drawing on a canvas #
# The drawing writes canvas calls as numbers (hazeljs-examples #
# world/draw); here each drawing function takes the numbers written so far #
# and returns them with its own on (make_ops.py), and the view hands the #
# list to a <hazel-canvas>, which replays it. The model is the clock, a #
# tick each animation frame, so the gnome walks #
'''
body = head + "\n".join(types) + '''
let ^dig = {
  type Model = Float;
  type Action = + Tick(Float);
  type Expansion = Float;
  let init = Pure(0.);
  let update = fun _m : Model -> fun a : Action -> case a | Tick(t) => Pure(t) end;
  let subs = fun _m : Model -> Sub.animation_frame_clock(fun t -> Tick(t));
''' + indent(gnome) + '''
  let rev_onto : ([Float], [Float]) -> [Float] = fun (xs, acc) -> case xs | [] => acc | x :: r => rev_onto(r, x :: acc) end;
  let look : Look = (size = 1., cap = 13382451., capDk = 10027008., brim = 10027008., coat = 3368601., coatDk = 2236962., cuff = 15658734., legFar = 3355443., hair = 15658734., hair2 = 13421772., hairDk = 10066329., brow = 10066329., nose = 2.9, beard = true, dress = false, apron = 0., braids = false, pigtails = false, ponytail = false, fringe = false, lashes = false, freckles = false, striped = false, stripe = 0.);
  let args : Float -> GnomeArgs = fun now -> (x = 240., y = 150., u = 120., d = 2, ready = true, moving = true, now = now, diving = false, loves = false, lamp = true, cheer = false, swim = false, stroke = false, poseT = 0., hasPose = false, tail = false, wag = 0., shod = false, finned = false, pi = 3.14159);
  let view = fun m : Model -> Pure(
    Html.node("hazel-canvas", [Attr.create("width", "480"), Attr.create("height", "320"), Attr.ops(rev_onto(gnome(args(m), look, [], 0.), []))], []));
  let expand = Functional(fun m : Model -> m);
  let shape = Block(50, 22)
} in

# A gnome, walking #
let t = ^^livelit(^dig(0.)) in
t
'''
open(sys.argv[1], "w").write(body)
print(len(body.split("\n")), "lines")
