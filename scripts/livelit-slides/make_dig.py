#!/usr/bin/env python3
"""(^ticket(998)) The Gnome Dig slides: Gnome dig (hazeljs-examples dig, its Hazel rules) as a user-defined livelit, drawn on
a <hazel-canvas>: the ground, boulders and ghosts by the slide's own drawing, the gnome by Gnome world's (made pure by
make_ops.py). Its state in the AST, or aside.

  python3 make_dig.py <out.hz> ast|aside"""
import os, sys, subprocess
HERE = os.path.dirname(os.path.abspath(__file__))
EX = os.path.expanduser("~/hazeljs-examples-ports")
mode = sys.argv[2] if len(sys.argv) > 2 else "ast"
# (^ticket(998)) DIG_ROOTS=n draws only a level's first n roots (a level has about 2,700), for measuring how the drawing's cost grows
ROOTS_MAX = os.environ.get("DIG_ROOTS", "100000") + "."
world_pre = open(f"{EX}/world/draw/preamble.hz").read().split("\n")
gtypes = [l for l in world_pre if l.startswith("type GnomeArgs ") or l.startswith("type Look ")]
dig_pre = open(f"{EX}/dig/rules/preamble.hz").read().rstrip()
dig = open(f"{EX}/dig/rules/Dig.hz").read().rstrip()
if not dig.endswith(";"): dig += ";"
scene = open(f"{EX}/dig/rules/Scene.hz").read().rstrip()
if not scene.endswith(";"): scene += ";"
gnome = subprocess.run([sys.executable, os.path.join(HERE, "make_ops.py"), "Gnome"], capture_output=True, text=True, check=True).stdout.rstrip()
if not gnome.endswith(";"): gnome += ";"
def indent(t): return "\n".join(("  " + l) if l.strip() else l for l in t.rstrip().split("\n"))

GLUE = r'''
# ---- The page's part, in Hazel: the clock, the keys, the drawing ---- #
# The keys held: the way to go (4 for none, a literal in the use's text, where -1 would be an expression), and the lantern and the love blast, each pressed once #
# the roots of the level being played (the scene's, made once a level: Scene.hz), and that level (99 for none yet) #
# and the drawing that changes only with the ground (made again when the ground's signature, sig, changes): the back layer (the ground, gems, roots in the cut face, the dug walls, the sun's shafts) and the front one (the roots crossing the holes), as the page keeps them on canvases of their own; 2,685 roots on level 1, too many to draw again each frame #
# (Matthew, 2026-12-08: robot play "human-paced" and "robot-paced") the robot's pace: flat out or not, the steps it takes a frame, and the quickest frame lately, which the steps a frame grow toward #
type Pace = (flat = Bool, burst = Float, gmin = Float);
type Model = (play = DigPlay, dir = Float, flash = Bool, blast = Bool, clock = Float, roots = [Line], rlevel = Float, back = [[Float]], front = [[Float]], sig = Float, bot = Bool, last = Float, pace = Pace);
type Action = + Tick(Float) + KeyDown(String) + KeyUp(String) + NewGame(Float) + Robot + FlatOut;
# The query's answer: the game now (score, gems left, lives, level, over) #
type Expansion = (score = Float, gems = Float, lives = Float, level = Float, over = Bool);
let init = Pure((play = Waiting, dir = 4., flash = false, blast = false, clock = 0., roots = [], rlevel = 99., back = [], front = [], sig = 0., bot = false, last = 0., pace = (flat = false, burst = 1., gmin = 100.)));
# the game being played, or the first one, made from the clock, before the first step #
let game_of : Model -> Game = fun m -> case m.play | Waiting => start(7.) | Playing(g) => g end;
let way_of : String -> Float = fun k ->
  if k == "ArrowUp" || k == "w" then 0. else if k == "ArrowRight" || k == "d" then 1.
  else if k == "ArrowDown" || k == "s" then 2. else if k == "ArrowLeft" || k == "a" then 3. else 4.;
# the way to go as the rules take it, -1 for none #
let want : Float -> Float = fun d -> if d >=. 4. then 0. -. 1. else d;
let with_keys : (Model, Float, Bool, Bool) -> Model = fun (m, d, fl, bl) -> (play = m.play, dir = d, flash = fl, blast = bl, clock = m.clock, roots = m.roots, rlevel = m.rlevel, back = m.back, front = m.front, sig = m.sig, bot = m.bot, last = m.last, pace = m.pace);
# a level's roots, made again only when the level changes #
let take_lines : ([Line], Float) -> [Line] = fun (ls, n) -> if n <=. 0. then [] else (case ls | [] => [] | l :: rest => l :: take_lines(rest, n -. 1.) end);
let roots_for : (Model, Game) -> ([Line], Float) = fun (m, g) -> if g.level ==. m.rlevel then (m.roots, m.rlevel) else (take_lines((scene(7., g.level, g.animals)).roots, ROOTS_MAX), g.level);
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
# a boulder, as Dig's page draws it: a grey stone with a lighter patch #
let rock_ops : ([Float], [Rock]) -> [Float] = fun (buf, rs) -> use Float in
  case rs
  | [] => buf
  | k :: rest =>
    let x = (k.c + 0.5) * u in
    let y = (k.r + 0.5) * u in
    let b = el(buf, 0., x, y, u * 0.44, u * 0.4, 7893356, 0) in
    rock_ops(el(b, 0., x - u * 0.12, y - u * 0.12, u * 0.18, u * 0.12, 11051678, neg(0.4)), rest)
  end;
# a disc, filled (an arc all the way round) #
let disc : ([Float], Float, Float, Float, Float) -> [Float] = fun (buf, col, x, y, r) ->
  w1(arcTo(fill(buf, 0., col), 0., x, y, r, 0., 7.), 0., 10.);
# a short line, stroked #
let stroke_line : ([Float], Float, Float, Float, Float, Float, Float) -> [Float] = fun (buf, col, lw, x0, y0, x1, y1) ->
  w1(ln(mv(line(buf, 0., col, lw), 0., x0, y0), 0., x1, y1), 0., 11.);
# a gold star, four points, going round over a stunned ghost #
let star : ([Float], Float, Float, Float) -> [Float] = fun (buf, sx, sy, z) -> use Float in
  let b = fill(buf, 0., 16638023) in
  let b = mv(b, 0., sx, sy - z) in let b = ln(b, 0., sx + z * 0.3, sy - z * 0.3) in let b = ln(b, 0., sx + z, sy) in
  let b = ln(b, 0., sx + z * 0.3, sy + z * 0.3) in let b = ln(b, 0., sx, sy + z) in let b = ln(b, 0., sx - z * 0.3, sy + z * 0.3) in
  let b = ln(b, 0., sx - z, sy) in let b = ln(b, 0., sx - z * 0.3, sy - z * 0.3) in
  w1(w1(b, 0., 9.), 0., 10.);
# the ghosts, as Dig's page draws them (Matthew: "let's show the ghosts with a scared face when they run, and an exclamation point"): red, two dark eyes; stunned, violet, eyes crossed, three gold stars going round; scared (in the sun's reach, or near the love shooter), pale and trembling, eyes wide, mouth an O, brows up, a yellow bubble with a red ! over it #
let ghost_one : ([Float], Mon, Bool, Float) -> [Float] = fun (buf, m, scared, now) -> use Float in
  let x = (m.c + 0.5) * u + (if scared then sin(now / 25) * u * 0.025 else 0) in
  let y = (m.r + 0.5) * u in
  let bob = sin(now / 160 + m.c) * u * 0.04 in
  let col = (if m.stun > 0 then 12891645 else if scared then 16557477 else 15680580) in
  let b = arcTo(fill(buf, 0., col), 0., x, y + bob, u * 0.38, 3.14159, 0) in
  let b = ln(b, 0., x + u * 0.38, y + u * 0.36) in
  let b = ln(b, 0., x + u * 0.33, y + u * 0.36) in let b = ln(b, 0., x + u * 0.11, y + u * 0.26) in
  let b = ln(b, 0., x - u * 0.11, y + u * 0.36) in let b = ln(b, 0., x - u * 0.33, y + u * 0.26) in
  let b = w1(w1(b, 0., 9.), 0., 10.) in
  let ey = y - u * 0.05 + bob in
  if m.stun > 0 then
    (let b = disc(disc(b, 16777215, x - u * 0.13, ey, u * 0.1), 16777215, x + u * 0.13, ey, u * 0.1) in
     let z = u * 0.05 in
     let b = stroke_line(b, 1120295, u * 0.035, x - u * 0.13 - z, ey - z, x - u * 0.13 + z, ey + z) in
     let b = stroke_line(b, 1120295, u * 0.035, x - u * 0.13 + z, ey - z, x - u * 0.13 - z, ey + z) in
     let b = stroke_line(b, 1120295, u * 0.035, x + u * 0.13 - z, ey - z, x + u * 0.13 + z, ey + z) in
     let b = stroke_line(b, 1120295, u * 0.035, x + u * 0.13 + z, ey - z, x + u * 0.13 - z, ey + z) in
     let a0 = now / 260 in
     let b = star(b, x + cos(a0) * u * 0.3, y - u * 0.52 + sin(a0) * u * 0.08, u * 0.08) in
     let b = star(b, x + cos(a0 + 2.094) * u * 0.3, y - u * 0.52 + sin(a0 + 2.094) * u * 0.08, u * 0.08) in
     star(b, x + cos(a0 + 4.189) * u * 0.3, y - u * 0.52 + sin(a0 + 4.189) * u * 0.08, u * 0.08))
  else if scared then
    (let sy = y - u * 0.07 + bob in
     let b = disc(disc(b, 16777215, x - u * 0.13, sy, u * 0.12), 16777215, x + u * 0.13, sy, u * 0.12) in
     let b = disc(disc(b, 1120295, x - u * 0.13, sy, u * 0.035), 1120295, x + u * 0.13, sy, u * 0.035) in
     let b = el(b, 0., x, y + u * 0.13 + bob, u * 0.06, u * 0.08, 1120295, 0) in
     let b = stroke_line(b, 8330525, u * 0.03, x - u * 0.24, y - u * 0.27 + bob, x - u * 0.06, y - u * 0.22 + bob) in
     let b = stroke_line(b, 8330525, u * 0.03, x + u * 0.24, y - u * 0.27 + bob, x + u * 0.06, y - u * 0.22 + bob) in
     let by = y - u * 0.72 + bob + sin(now / 90) * u * 0.03 in
     let b = el(b, 0., x, by, u * 0.15, u * 0.2, 16707722, 0) in
     let b = rect(fill(b, 0., 12131356), 0., x - u * 0.025, by - u * 0.12, u * 0.05, u * 0.15) in
     disc(b, 12131356, x, by + u * 0.09, u * 0.03))
  else
    disc(disc(b, 1120295, x - u * 0.11, y - u * 0.04 + bob, u * 0.05), 1120295, x + u * 0.15, y - u * 0.04 + bob, u * 0.05);
let ghost_ops : ([Float], [Mon], Game, Float) -> [Float] = fun (buf, ms, g, now) -> use Float in
  case ms
  | [] => buf
  | m :: rest =>
    let scared = m.stun <= 0 && (sunlit(g.cells, g.rocks, m.c, m.r) || (g.loves && absi(m.c - g.px) + absi(m.r - g.py) <= 3)) in
    ghost_ops(ghost_one(buf, m, scared, now), rest, g, now)
  end;
# ---- the roots, the dug cells' walls, and the sun's shafts (as Dig's page draws them; hundredths of a cell to pixels: v * u / 100) #
let px : Float -> Float = fun v -> use Float in v * u / 100;
# a path of squares, the cells that pass a test, to clip to: earth (dug false) or dug out (dug true) #
let cell_rects : ([Float], [Float], Float, Bool) -> [Float] = fun (buf, cs, i, dug) -> use Float in
  case cs
  | [] => buf
  | v :: rest =>
    let r = floor(i / w) in
    let c = md(i, w) in
    let keep = r >= 1 && (if dug then v == 0 else v != 0) in
    cell_rects((if keep then w5(buf, 0., 47., c * u, r * u, u + 0.5, u + 0.5) else buf), rest, i + 1, dug)
  end;
let clip_cells : ([Float], [Float], Bool) -> [Float] = fun (buf, cs, dug) ->
  w1(cell_rects(w1(w1(buf, 0., 14.), 0., 6.), cs, 0., dug), 0., 15.);
# one root, a stroke from end to end, moved by (dx, dy) #
let root_line : ([Float], Line, Float, Float) -> [Float] = fun (buf, l, dx, dy) -> use Float in
  w1(ln(mv(buf, 0., px(l.x0) + dx, px(l.y0) + dy), 0., px(l.x1) + dx, px(l.y1) + dy), 0., 11.);
let roots_cut : ([Float], [Line]) -> [Float] = fun (buf, ls) -> use Float in
  case ls
  | [] => buf
  | l :: rest =>
    let lw = (if px(l.w) < 1 then 1 else px(l.w)) in
    let b = root_line(line(buf, 0., 2364938, lw), l, 0, 0) in
    let b = (if l.w >= 9 then root_line(line(b, 0., 4006932, (if px(l.w) * 0.35 < 0.6 then 0.6 else px(l.w) * 0.35)), l, neg(1), neg(1)) else b) in
    roots_cut(b, rest)
  end;
let roots_faint : ([Float], [Line]) -> [Float] = fun (buf, ls) -> use Float in
  case ls | [] => buf | l :: rest => roots_faint(root_line(line(buf, 0., 11569763, (if px(l.w) < 1 then 1 else px(l.w))), l, 0, px(45)), rest) end;
# the roots that ran where a hole is, still crossing it, nearest of all, the gnome and the ghosts behind them (Matthew: "in the dug out holes, let's retain foreground roots too, to make multiple layers"): a shadow on the wall behind, the wood, a lighter top #
let roots_front : ([Float], [Line]) -> [Float] = fun (buf, ls) -> use Float in
  case ls
  | [] => buf
  | l :: rest =>
    if l.w < 5 then roots_front(buf, rest) else
    let lw = px(l.w) in
    let b = root_line(lineA(buf, 0., (5., 2., 1., 450.), lw * 1.05), l, u * 0.05, u * 0.07) in
    let b = root_line(line(b, 0., 5978658, lw), l, 0, 0) in
    let b = (if lw * 0.35 >= 0.8 then root_line(line(b, 0., 9069632, lw * 0.35), l, neg(u * 0.012), neg(u * 0.012)) else b) in
    roots_front(b, rest)
  end;
# each root's strokes a chunk of its own, newest first: a layer is a list of chunks, none long (a compiled view's argument is walked recursively at its entry, and one list 100,000 long overflows the stack; Attr.ops_rev_chunks flattens them) #
let chunks_of : ([[Float]], [Line], Line -> [Float]) -> [[Float]] = fun (acc, ls, f) ->
  case ls | [] => acc | l :: rest => chunks_of(f(l) :: acc, rest, f) end;
let root_cut_one : Line -> [Float] = fun l -> roots_cut([], [l]);
let root_faint_one : Line -> [Float] = fun l -> roots_faint([], [l]);
let root_front_one : Line -> [Float] = fun l -> roots_front([], [l]);
# a dug cell's back wall: its depth's earth, darker #
let wall_ops : ([Float], [Float], Float) -> [Float] = fun (buf, cs, i) -> use Float in
  case cs
  | [] => buf
  | v :: rest =>
    let r = floor(i / w) in
    wall_ops((if r >= 1 && v == 0 then rect(fill(buf, 0., (if r < 5 then 3746580 else if r < 10 then 3156240 else 2565652)), 0., md(i, w) * u, r * u, u + 0.5, u + 0.5) else buf), rest, i + 1)
  end;
# the sun's shafts (the sun 12.2 cells across, 2.1 above the ground): into every dug cell the sun reaches (the rules' sunlit, at its middle), a beam from each open cell of the top row, a warm light fading down, three brighter rays in each #
let lit_rects : ([Float], Game, [Float], Float) -> [Float] = fun (buf, g, cs, i) -> use Float in
  case cs
  | [] => buf
  | v :: rest =>
    let r = floor(i / w) in
    let c = md(i, w) in
    lit_rects((if r >= 1 && v == 0 && !rock_at(g.rocks, c, r) && sunlit(g.cells, g.rocks, c, r) then w5(buf, 0., 47., c * u, r * u, u + 0.5, u + 0.5) else buf), g, rest, i + 1)
  end;
let ray : ([Float], Float, Float, Float, Float, Float, Float) -> [Float] = fun (buf, k, f, wd, sx, t, far) -> use Float in
  let ox = (k + f) * u in
  w1(ln(mv(lineA(buf, 0., (255., 250., 225., 230.), u * wd), 0., ox, u), 0., sx + (ox - sx) * t, far), 0., 11.);
let beams : ([Float], Game, Float) -> [Float] = fun (buf, g, k) -> use Float in
  if k >= w then buf else
  if cell(g.cells, k, 1) != 0 || rock_at(g.rocks, k, 1) then beams(buf, g, k + 1) else
  let sx = 12.2 * u in
  let sy = neg(2.1) * u in
  let far = h * u + u in
  let t = (far - sy) / (u - sy) in
  let ax = k * u in
  let bx = (k + 1) * u in
  let b = w8(w1(buf, 0., 6.), 0., 30., u, far, 255, 240, 190, 320, 60) in
  let b = mv(b, 0., ax, u) in
  let b = ln(b, 0., bx, u) in
  let b = ln(b, 0., sx + (bx - sx) * t, far) in
  let b = ln(b, 0., sx + (ax - sx) * t, far) in
  let b = w1(w1(b, 0., 9.), 0., 10.) in
  beams(ray(ray(ray(b, k, 0.2, 0.05, sx, t, far), k, 0.5, 0.09, sx, t, far), k, 0.8, 0.04, sx, t, far), g, k + 1);
let shafts_ops : ([Float], Game) -> [Float] = fun (buf, g) ->
  let b = lit_rects(w1(w1(buf, 0., 14.), 0., 6.), g, g.cells, 0.) in
  w1(beams(w1(b, 0., 15.), g, 0.), 0., 16.);
# the gnome, Gnome world's, in his cell, facing the way he faces #
let look : Look = (size = 1., cap = 13382451., capDk = 10027008., brim = 10027008., coat = 3368601., coatDk = 2236962., cuff = 15658734., legFar = 3355443., hair = 15658734., hair2 = 13421772., hairDk = 10066329., brow = 10066329., nose = 2.9, beard = true, dress = false, apron = 0., braids = false, pigtails = false, ponytail = false, fringe = false, lashes = false, freckles = false, striped = false, stripe = 0.);
let gnome_args : (Game, Float, Bool) -> GnomeArgs = fun (g, now, moving) -> use Float in
  (x = (g.px + 0.5) * u, y = (g.py + 0.3) * u, u = u, d = (if g.pd == 0 then 0 else if g.pd == 1 then 1 else if g.pd == 3 then 3 else 2),
   ready = g.flash <= 0, moving = moving, now = now, diving = g.diving, loves = g.loves, lamp = true, cheer = false, swim = false,
   stroke = false, poseT = 0, hasPose = false, tail = false, wag = 0, shod = false, finned = false, pi = 3.14159);
let rev_onto : ([Float], [Float]) -> [Float] = fun (xs, acc) -> case xs | [] => acc | x :: r => rev_onto(r, x :: acc) end;
# the ground's signature: its cells (each weighted by its place) and the boulders' places; the back and front layers are made again only when it changes #
let sig_cells : ([Float], Float, Float) -> Float = fun (cs, i, acc) -> use Float in case cs | [] => acc | v :: rest => sig_cells(rest, i + 1, acc + v * (i + 1)) end;
# the boulders' places as a sum, the same in any order: a step gives the boulders back in reverse order (Dig's roll), and a sum that weighed their order changed at every step, so both layers, about 106,000 numbers, were made again each frame (^ticket(998)) #
let sig_rocks : ([Rock], Float) -> Float = fun (rs, acc) -> use Float in case rs | [] => acc | k :: rest => let p = k.r * 14 + k.c + 1 in sig_rocks(rest, acc + p * p) end;
let ground_sig : Game -> Float = fun g -> use Float in sig_cells(g.cells, 0, 0) + sig_rocks(g.rocks, 0) * 1000;
let back_ops : (Game, [Line]) -> [[Float]] = fun (g, rs) ->
  let a1 = [cells_ops([], g.cells, 0.)] in
  let a2 = w2(clip_cells([], g.cells, false), 0., 32., 1.) :: a1 in
  let a3 = chunks_of(a2, rs, root_cut_one) in
  let a4 = w1([], 0., 16.) :: a3 in
  let a5 = wall_ops([], g.cells, 0.) :: a4 in
  let a6 = w2(w2(clip_cells([], g.cells, true), 0., 20., 0.2), 0., 32., 1.) :: a5 in
  let a7 = chunks_of(a6, rs, root_faint_one) in
  let a8 = w1([], 0., 16.) :: a7 in
  shafts_ops([], g) :: a8;
let front_ops : (Game, [Line]) -> [[Float]] = fun (g, rs) ->
  let a1 = [w2(w2(clip_cells([], g.cells, true), 0., 20., 0.92), 0., 32., 1.)] in
  w1([], 0., 16.) :: chunks_of(a1, rs, root_front_one);
# what moves, drawn each frame: the boulders, the ghosts, the gnome #
let mid_ops : Model -> [Float] = fun m ->
  let g = game_of(m) in
  let b = rock_ops([], g.rocks) in
  let b = ghost_ops(b, g.mons, g, m.clock) in
  gnome(gnome_args(g, m.clock, m.dir <. 4.), look, b, 0.);
let layer = fun ops : [Float] ->
  Html.node("hazel-canvas", [Attr.create("width", "560"), Attr.create("height", "640"), Attr.style([("position", "absolute"), ("left", "0"), ("top", "0")]), Attr.ops_rev(ops)], []);
let layer_chunks = fun ops : [[Float]] ->
  Html.node("hazel-canvas", [Attr.create("width", "560"), Attr.create("height", "640"), Attr.style([("position", "absolute"), ("left", "0"), ("top", "0")]), Attr.ops_rev_chunks(ops)], []);
# one game step (1/60 s); ticks, below, takes as many as the wall clock says #
let tick1 : (Model, Float, Bool) -> Model = fun (m, now, layers) ->
    let g = game_of(m) in
  # (^ticket(1002)) 🤖 Hazel plays: Dig's own robot chooses the step's way, lantern and blast #
  let c = (if m.bot then robot(g) else (dir = want(m.dir), flash = m.flash, blast = m.blast)) in
  let g2 = step(g, c.dir, c.flash, c.blast) in
  let (rs, rl) = roots_for(m, g2) in
  let sg = ground_sig(g2) in
  # (the drawing's layers only for a step that is drawn: flat out, a frame's steps but the last keep the last layers and their signature, so the last step makes them once) #
  let same = !layers || (sg ==. m.sig && rl ==. m.rlevel && m.rlevel <. 99.) in
  let (bk, fr) = (if same then (m.back, m.front) else (back_ops(g2, rs), front_ops(g2, rs))) in
  (play = Playing(g2), dir = m.dir, flash = false, blast = false, clock = now, roots = rs, rlevel = rl, back = bk, front = fr, sig = (if layers then sg else m.sig), bot = m.bot, last = m.last, pace = m.pace);
let step_ms = 1000. /. 60.;
let with_last : (Model, Float) -> Model = fun (m, t) -> (play = m.play, dir = m.dir, flash = m.flash, blast = m.blast, clock = m.clock, roots = m.roots, rlevel = m.rlevel, back = m.back, front = m.front, sig = m.sig, bot = m.bot, last = t, pace = m.pace);
let run_ticks : (Model, Float, Float) -> Model = fun (m, now, n) -> if n <=. 0. then m else run_ticks(tick1(m, now, n <=. 1.), now, n -. 1.);
# A fixed step: a game step for each 1/60 s of the wall clock, at most 4 a frame, whatever the display's rate (one step a frame ran the game 2.75 times fast on a 165 Hz screen) #
let paced : Pace = (flat = false, burst = 1., gmin = 100.);
let with_bot : (Model, Bool, Pace) -> Model = fun (m, b, p) -> (play = m.play, dir = 4., flash = false, blast = false, clock = m.clock, roots = m.roots, rlevel = m.rlevel, back = m.back, front = m.front, sig = m.sig, bot = b, last = m.last, pace = p);
# R: off, then at your pace, then flat out, then off #
let robot_next : Model -> Model = fun m ->
  if !m.bot then with_bot(m, true, paced) else if !m.pace.flat then with_bot(m, true, (flat = true, burst = 1., gmin = 100.)) else with_bot(m, false, paced);
# Flat out: as many steps a frame as keep the frames as quick as the quickest lately (the display's own rate); a quick frame grows them by a quarter, a slow one cuts them by a fifth #
let flat_out : (Model, Float) -> Model = fun (m, now) ->
  let p = m.pace in
  let gap = (if m.last <=. 0. then 16. else now -. m.last) in
  let gmin = (if gap <. p.gmin then gap else p.gmin *. 1.01 +. 0.01) in
  let grown = p.burst *. 1.25 +. 1. in
  let cut = p.burst *. 0.8 in
  let burst = (if gap <=. gmin *. 1.25 +. 1. then (if grown >. 5000. then 5000. else grown) else (if cut <. 1. then 1. else cut)) in
  let m2 = with_last(run_ticks(m, now, floor(p.burst)), now) in
  with_bot(m2, true, (flat = true, burst = burst, gmin = gmin));
let ticks : (Model, Float) -> Model = fun (m, now) ->
  # the robot plays on: a game over, a new one #
  if m.bot && game_of(m).over then with_bot((play = Playing(start(now)), dir = 4., flash = false, blast = false, clock = m.clock, roots = m.roots, rlevel = 99., back = [], front = [], sig = 0., bot = true, last = m.last, pace = m.pace), true, m.pace) else
  if m.bot && m.pace.flat then flat_out(m, now) else
  let gap = now -. m.last in
  if m.last <=. 0. || gap >. 250. || gap <. 0. then with_last(tick1(m, now, true), now) else
  let n = floor(gap /. step_ms) in
  if n <. 1. then m else with_last(run_ticks(m, now, (if n >. 4. then 4. else n)), m.last +. n *. step_ms);
let update = fun m : Model -> fun a : Action ->
  case a
  | Tick(now) => Pure(ticks(m, now))
  | KeyDown(k) =>
    Pure(if k == "f" || k == " " then with_keys(m, m.dir, true, m.blast)
         else if k == "l" then with_keys(m, m.dir, m.flash, true)
         else if k == "r" || k == "R" then robot_next(m)
         else (let d = way_of(k) in if d <. 4. then with_keys(m, d, m.flash, m.blast) else m))
  | KeyUp(k) => Pure(if way_of(k) ==. m.dir then with_keys(m, 4., m.flash, m.blast) else m)
  | NewGame(seed) => Pure((play = Playing(start(seed)), dir = 4., flash = false, blast = false, clock = m.clock, roots = m.roots, rlevel = 99., back = [], front = [], sig = 0., bot = m.bot, last = m.last, pace = m.pace))
  | Robot => Pure(if m.bot && !m.pace.flat then with_bot(m, false, paced) else with_bot(m, true, paced))
  | FlatOut => Pure(if m.bot && m.pace.flat then with_bot(m, false, paced) else with_bot(m, true, (flat = true, burst = 1., gmin = 100.)))
  end;
let num : Float -> String = fun x -> string_of_int(int_of_float(x));
let new_game_style : Bool -> [(String, String)] = fun over ->
  if over then [("background", "#ffd166"), ("color", "#3b2a00"), ("font-weight", "700"), ("border", "2px solid #b8860b")] else [];
let view = fun m : Model -> Pure(
  let g = game_of(m) in
  Html.div([Attr.style([("display", "flex"), ("gap", "0.8em"), ("align-items", "flex-start"), ("font-family", "system-ui, sans-serif")])], [
    Html.div([Attr.create("tabindex", "0"), Attr.title("click, then: arrows to dig, F the lantern, L the love blast, R the robot"),
              Attr.on_key_down(fun (e : Attr.KeyEvent) -> KeyDown(e.key)),
              Attr.on_key_up(fun (e : Attr.KeyEvent) -> KeyUp(e.key))], [
      Html.div([Attr.style([("position", "relative"), ("width", "560px"), ("height", "640px")])], [layer_chunks(m.back), layer(mid_ops(m)), layer_chunks(m.front)])
    ]),
    Html.div([Attr.style([("display", "flex"), ("flex-direction", "column"), ("gap", "0.4em")])], [
      Html.div([Attr.style([("font-weight", "600")])], [Html.text("Gnome Dig, level " ++ num(g.level +. 1.))]),
      Html.div([], [Html.text("score " ++ num(g.score))]),
      Html.div([], [Html.text("gems left " ++ num(g.gems))]),
      Html.div([], [Html.text("lives " ++ num(g.lives) ++ (if g.over then ", game over" else ""))]),
      Html.button([Attr.on_click(NewGame(m.clock)), Attr.style(new_game_style(g.over))], [Html.text("new game")]),
      Html.button([Attr.on_click(Robot), Attr.title("Dig's robot, in Hazel, plays at the game's own speed (R; again to stop)"), Attr.style(if m.bot && !m.pace.flat then [("font-weight", "700")] else [])], [Html.text(if m.bot && !m.pace.flat then "🤖 stop" else "🤖 at your pace")]),
      Html.button([Attr.on_click(FlatOut), Attr.title("the robot plays as fast as it can, as many steps a frame as keep the frames quick (R twice; again to stop)"), Attr.style(if m.bot && m.pace.flat then [("font-weight", "700")] else [])], [Html.text(if m.bot && m.pace.flat then "🤖 stop" else "🤖 flat out")])
    ])
  ]));
let expand = Functional(fun m : Model -> let g = game_of(m) in (score = g.score, gems = g.gems, lives = g.lives, level = g.level, over = g.over));
let shape = Block(90, 42)
'''

head = ("# Gnome Dig (^ticket(998)): Gnome dig's rules as a livelit, its ground and #\n"
        "# ghosts drawn by the slide, its gnome by Gnome world's own Hazel drawing, #\n"
        "# all on a canvas (a <hazel-canvas> replaying a list of numbers). Click #\n"
        "# the ground, then: arrows to dig, F the lantern, L the love blast, R for #\n# the robot (🤖 Hazel plays, Dig's own robot in Hazel) #\n")
uses = {
 "ast": "# The game, its state in the text #\nlet dig = ^^livelit(^dig((play = Waiting, dir = 4., flash = false, blast = false, clock = 0., roots = [], rlevel = 99., back = [], front = [], sig = 0., bot = false, last = 0., pace = (flat = false, burst = 1., gmin = 100.)))) in\ndig\n",
 "aside": "# The game, its state aside, under this key #\nlet aside = fun (key : String, snapshot) -> snapshot in\nlet dig = ^^livelit(^dig(aside(\"8d3f2c71-5a4e-4b9d-9e26-0c7f3a1b2998\", (play = Waiting, dir = 4., flash = false, blast = false, clock = 0., roots = [], rlevel = 99., back = [], front = [], sig = 0., bot = false, last = 0., pace = (flat = false, burst = 1., gmin = 100.))))) in\ndig\n",
}[mode]
out = (head + "\n".join(gtypes) + "\n" + dig_pre + "\n# A game waiting for its first step, or being played #\ntype DigPlay = + Waiting + Playing(Game) in\n\nlet ^dig = {\n" + indent(dig) + "\n" + indent(scene) + "\n" + indent(gnome) + "\n" + indent(GLUE) + "\n} in\n\n" + uses)
out = out.replace("ROOTS_MAX", ROOTS_MAX)
open(sys.argv[1], "w").write(out)
print(len(out.split("\n")), "lines")
