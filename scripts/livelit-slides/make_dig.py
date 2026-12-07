#!/usr/bin/env python3
"""(^ticket(998)) The Gnome Dig slides: Gnome dig (hazeljs-examples dig, its Hazel rules) as a user-defined livelit, drawn on
a <hazel-canvas>: the ground, boulders and ghosts by the slide's own drawing, the gnome by Gnome world's (made pure by
make_ops.py). Its state in the AST, or aside.

  python3 make_dig.py <out.hz> ast|aside"""
import os, sys, subprocess
HERE = os.path.dirname(os.path.abspath(__file__))
EX = os.path.expanduser("~/hazeljs-examples-ports")
mode = sys.argv[2] if len(sys.argv) > 2 else "ast"
world_pre = open(f"{EX}/world/draw/preamble.hz").read().split("\n")
gtypes = [l for l in world_pre if l.startswith("type GnomeArgs ") or l.startswith("type Look ")]
dig_pre = open(f"{EX}/dig/rules/preamble.hz").read().rstrip()
dig = open(f"{EX}/dig/rules/Dig.hz").read().rstrip()
if not dig.endswith(";"): dig += ";"
gnome = subprocess.run([sys.executable, os.path.join(HERE, "make_ops.py"), "Gnome"], capture_output=True, text=True, check=True).stdout.rstrip()
if not gnome.endswith(";"): gnome += ";"
def indent(t): return "\n".join(("  " + l) if l.strip() else l for l in t.rstrip().split("\n"))

GLUE = r'''
# ---- The page's part, in Hazel: the clock, the keys, the drawing ---- #
# The keys held: the way to go (4 for none, a literal in the use's text, where -1 would be an expression), and the lantern and the love blast, each pressed once #
type Model = (play = DigPlay, dir = Float, flash = Bool, blast = Bool, clock = Float);
type Action = + Tick(Float) + KeyDown(String) + KeyUp(String) + NewGame(Float);
# The query's answer: the game now (score, gems left, lives, level, over) #
type Expansion = (score = Float, gems = Float, lives = Float, level = Float, over = Bool);
let init = Pure((play = Waiting, dir = 4., flash = false, blast = false, clock = 0.));
# the game being played, or the first one, made from the clock, before the first step #
let game_of : Model -> Game = fun m -> case m.play | Waiting => start(7.) | Playing(g) => g end;
let way_of : String -> Float = fun k ->
  if k == "ArrowUp" || k == "w" then 0. else if k == "ArrowRight" || k == "d" then 1.
  else if k == "ArrowDown" || k == "s" then 2. else if k == "ArrowLeft" || k == "a" then 3. else 4.;
# the way to go as the rules take it, -1 for none #
let want : Float -> Float = fun d -> if d >=. 4. then 0. -. 1. else d;
let with_keys : (Model, Float, Bool, Bool) -> Model = fun (m, d, fl, bl) -> (play = m.play, dir = d, flash = fl, blast = bl, clock = m.clock);
let update = fun m : Model -> fun a : Action ->
  case a
  | Tick(now) =>
    Pure((play = Playing(step(game_of(m), want(m.dir), m.flash, m.blast)), dir = m.dir, flash = false, blast = false, clock = now))
  | KeyDown(k) =>
    Pure(if k == "f" || k == " " then with_keys(m, m.dir, true, m.blast)
         else if k == "l" then with_keys(m, m.dir, m.flash, true)
         else (let d = way_of(k) in if d <. 4. then with_keys(m, d, m.flash, m.blast) else m))
  | KeyUp(k) => Pure(if way_of(k) ==. m.dir then with_keys(m, 4., m.flash, m.blast) else m)
  | NewGame(seed) => Pure((play = Playing(start(seed)), dir = 4., flash = false, blast = false, clock = m.clock))
  end;
let subs = fun _m : Model -> Sub.animation_frame_clock(fun t -> Tick(t));
# a cell's size on the canvas, in pixels #
let u : Float = 40.;
# the ground's colours: the sky, earth by depth, a dug cell, bedrock, a gem #
let earth : Float -> Float = fun r -> if r <. 5. then 9136424. else if r <. 10. then 7562018. else 5987867.;
# a gem: a diamond, light blue, with a white glint #
let gem_ops : ([Float], Float, Float) -> [Float] = fun (buf, x, y) -> use Float in
  let b = fill(buf, 0., 6737151.) in
  let b = mv(b, 0., x, y - 9) in let b = ln(b, 0., x + 8, y) in let b = ln(b, 0., x, y + 9) in let b = ln(b, 0., x - 8, y) in
  let b = w1(w1(b, 0., 9.), 0., 10.) in
  rect(fill(b, 0., 16777215.), 0., x - 2, y - 5, 3, 3);
let cell_ops : ([Float], Float, Float) -> [Float] = fun (buf, i, v) -> use Float in
  let c = md(i, w) in
  let r = floor(i / w) in
  let x = c * u in
  let y = r * u in
  if r == 0 then rect(fill(buf, 0., 8900331.), 0., x, y, u, u)
  else if v == 0 then rect(fill(buf, 0., 2433049.), 0., x, y, u, u)
  else if v == 3 then rect(fill(buf, 0., 6908265.), 0., x, y, u, u)
  else
    (let b1 = rect(fill(buf, 0., earth(r)), 0., x, y, u, u) in
     if v == 2 then gem_ops(b1, x + u / 2, y + u / 2) else b1);
let cells_ops : ([Float], [Float], Float) -> [Float] = fun (buf, cs, i) ->
  case cs | [] => buf | v :: rest => cells_ops(cell_ops(buf, i, v), rest, i +. 1.) end;
# a boulder: a grey disc, darker below #
let rock_ops : ([Float], [Rock]) -> [Float] = fun (buf, rs) -> use Float in
  case rs
  | [] => buf
  | k :: rest =>
    let x = (k.c + 0.5) * u in
    let y = (k.r + 0.5) * u in
    let b = el(buf, 0., x, y + 2, 17, 15, 5263440., 0) in
    rock_ops(el(b, 0., x - 2, y - 2, 15, 13, 9211020., 0), rest)
  end;
# a ghost: a round head, a wavy hem, two eyes; blue and still when stunned #
let ghost_ops : ([Float], [Mon]) -> [Float] = fun (buf, ms) -> use Float in
  case ms
  | [] => buf
  | m :: rest =>
    let x = (m.c + 0.5) * u in
    let y = (m.r + 0.5) * u in
    let col = (if m.stun > 0 then 7184383. else 15790320.) in
    let b = fill(buf, 0., col) in
    let b = arcTo(b, 0., x, y - 2, 13, 3.14159, 0) in
    let b = ln(b, 0., x + 13, y + 14) in let b = ln(b, 0., x + 8, y + 10) in let b = ln(b, 0., x + 4, y + 14) in
    let b = ln(b, 0., x, y + 10) in let b = ln(b, 0., x - 4, y + 14) in let b = ln(b, 0., x - 8, y + 10) in
    let b = ln(b, 0., x - 13, y + 14) in
    let b = w1(w1(b, 0., 9.), 0., 10.) in
    let b = el(b, 0., x - 5, y - 4, 2.6, 3.4, 1579032., 0) in
    ghost_ops(el(b, 0., x + 5, y - 4, 2.6, 3.4, 1579032., 0), rest)
  end;
# the gnome, Gnome world's, in his cell, facing the way he faces #
let look : Look = (size = 1., cap = 13382451., capDk = 10027008., brim = 10027008., coat = 3368601., coatDk = 2236962., cuff = 15658734., legFar = 3355443., hair = 15658734., hair2 = 13421772., hairDk = 10066329., brow = 10066329., nose = 2.9, beard = true, dress = false, apron = 0., braids = false, pigtails = false, ponytail = false, fringe = false, lashes = false, freckles = false, striped = false, stripe = 0.);
let gnome_args : (Game, Float, Bool) -> GnomeArgs = fun (g, now, moving) -> use Float in
  (x = (g.px + 0.5) * u, y = (g.py + 0.3) * u, u = u, d = (if g.pd == 0 then 0 else if g.pd == 1 then 1 else if g.pd == 3 then 3 else 2),
   ready = g.flash <= 0, moving = moving, now = now, diving = g.diving, loves = g.loves, lamp = true, cheer = false, swim = false,
   stroke = false, poseT = 0, hasPose = false, tail = false, wag = 0, shod = false, finned = false, pi = 3.14159);
let rev_onto : ([Float], [Float]) -> [Float] = fun (xs, acc) -> case xs | [] => acc | x :: r => rev_onto(r, x :: acc) end;
let ground_ops : Model -> [Float] = fun m ->
  let g = game_of(m) in
  let b = cells_ops([], g.cells, 0.) in
  let b = rock_ops(b, g.rocks) in
  let b = ghost_ops(b, g.mons) in
  rev_onto(gnome(gnome_args(g, m.clock, m.dir <. 4.), look, b, 0.), []);
let num : Float -> String = fun x -> string_of_int(int_of_float(x));
let new_game_style : Bool -> [(String, String)] = fun over ->
  if over then [("background", "#ffd166"), ("color", "#3b2a00"), ("font-weight", "700"), ("border", "2px solid #b8860b")] else [];
let view = fun m : Model -> Pure(
  let g = game_of(m) in
  Html.div([Attr.style([("display", "flex"), ("gap", "0.8em"), ("align-items", "flex-start"), ("font-family", "system-ui, sans-serif")])], [
    Html.div([Attr.create("tabindex", "0"), Attr.title("click, then: arrows to dig, F the lantern, L the love blast"),
              Attr.on_key_down(fun (e : Attr.KeyEvent) -> KeyDown(e.key)),
              Attr.on_key_up(fun (e : Attr.KeyEvent) -> KeyUp(e.key))], [
      Html.node("hazel-canvas", [Attr.create("width", "560"), Attr.create("height", "640"), Attr.ops(ground_ops(m))], [])
    ]),
    Html.div([Attr.style([("display", "flex"), ("flex-direction", "column"), ("gap", "0.4em")])], [
      Html.div([Attr.style([("font-weight", "600")])], [Html.text("Gnome Dig, level " ++ num(g.level +. 1.))]),
      Html.div([], [Html.text("score " ++ num(g.score))]),
      Html.div([], [Html.text("gems left " ++ num(g.gems))]),
      Html.div([], [Html.text("lives " ++ num(g.lives) ++ (if g.over then ", game over" else ""))]),
      Html.button([Attr.on_click(NewGame(m.clock)), Attr.style(new_game_style(g.over))], [Html.text("new game")])
    ])
  ]));
let expand = Functional(fun m : Model -> let g = game_of(m) in (score = g.score, gems = g.gems, lives = g.lives, level = g.level, over = g.over));
let shape = Block(90, 42)
'''

head = ("# Gnome Dig (^ticket(998)): Gnome dig's rules as a livelit, its ground and #\n"
        "# ghosts drawn by the slide, its gnome by Gnome world's own Hazel drawing, #\n"
        "# all on a canvas (a <hazel-canvas> replaying a list of numbers). Click #\n"
        "# the ground, then: arrows to dig, F the lantern, L the love blast #\n")
uses = {
 "ast": "# The game, its state in the text #\nlet dig = ^^livelit(^dig((play = Waiting, dir = 4., flash = false, blast = false, clock = 0.))) in\ndig\n",
 "aside": "# The game, its state aside, under this key #\nlet aside = fun (key : String, snapshot) -> snapshot in\nlet dig = ^^livelit(^dig(aside(\"8d3f2c71-5a4e-4b9d-9e26-0c7f3a1b2998\", (play = Waiting, dir = 4., flash = false, blast = false, clock = 0.)))) in\ndig\n",
}[mode]
out = (head + "\n".join(gtypes) + "\n" + dig_pre + "\n# A game waiting for its first step, or being played #\ntype DigPlay = + Waiting + Playing(Game) in\n\nlet ^dig = {\n" + indent(dig) + "\n" + indent(gnome) + "\n" + indent(GLUE) + "\n} in\n\n" + uses)
open(sys.argv[1], "w").write(out)
print(len(out.split("\n")), "lines")
