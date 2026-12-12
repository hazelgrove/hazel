#!/usr/bin/env python3
"""(^ticket(1018)) The Gnome World slide: Gnome world (hazeljs-examples world, its Hazel rules) as a user-defined livelit, its
model foreign, drawn on a <hazel-canvas>. Bit by bit (Matthew, 2026-12-12): level 1 only (seed 7); digging, gems and falling
boulders; trees with ladders, platforms and tree houses; other gnomes, birds and squirrels; the magic carpet from the start;
a HUD with the minimap. Out: levels 2 and 3, power-ups, beavers, water, weather, wind, music.

This bit (1): the land from the world's plan (World.plan(7), its surface and layers, as the page's land makes them), kept in
columns (a dig makes one column again); the gnome's step by the world's own rules (World.step, its window of tiles packed
as the rules read it); digging; a camera that eases after the gnome, so the world scrolls smoothly sideways.

  python3 make_world.py <out.hz>"""
import os, re, sys, subprocess
HERE = os.path.dirname(os.path.abspath(__file__))
EX = os.path.expanduser("~/hazeljs-examples-ports")

# the rules' vocabulary, less the beavers' types that hold the page's objects (Obj), which #3010's Hazel has not
pre = open(f"{EX}/world/rules/preamble.hz").read().split("\n")
skip = ("type Tree ", "type BeaverAt ", "type DamLogs ", "type Riv ", "type Dam ", "type Clock ", "type NearBy ")
rules_pre = "\n".join(l for l in pre if not l.startswith(skip))
world_draw_pre = open(f"{EX}/world/draw/preamble.hz").read().split("\n")
gtypes = [l for l in world_draw_pre if l.startswith("type GnomeArgs ") or l.startswith("type Look ")]
world = open(f"{EX}/world/rules/World.hz").read().rstrip()
if not world.endswith(";"): world += ";"
boulder = open(f"{EX}/world/rules/Boulder.hz").read().rstrip().replace("let step :", "let boulder_step :", 1)
if not boulder.endswith(";"): boulder += ";"
gnome = subprocess.run([sys.executable, os.path.join(HERE, "make_ops.py"), "Gnome"], capture_output=True, text=True, check=True).stdout.rstrip()
if not gnome.endswith(";"): gnome += ";"
def indent(t): return "\n".join(("  " + l) if l.strip() else l for l in t.rstrip().split("\n"))

GLUE = r'''
# ---- The slide's part (^ticket(1018), bit 1): the land, the gnome, the camera ---- #
# The world's size, as the rules have it: 896 tiles across, 208 down #
let ww : Int = 896;
let wh : Int = 208;
# A tile as the rules read it in the gnome's window (World.tile): what is there (0 open, 1 to 7 ground, 8 masonry, 9 timber, 10 a boulder, 11 a platform), and later 32 if it can be climbed and 64 times its shape #
type Model = (play = Play, keys = Keys, camx = Float, camy = Float, clock = Float, last = Float, moving = Bool);
type Action = + Tick(Float) + KeyDown(String) + KeyUp(String);
type Expansion = (x = Float, y = Float, gems = Float, hearts = Float);
let no_keys : Keys = (left = false, right = false, up = false, down = false, dig = false, dash = false, jump = false);
let init = Pure((play = Waiting, keys = no_keys, camx = 0., camy = 0., clock = 0., last = 0., moving = false));
# ---- the land, as the page makes it (landJS, world/make/Ground.hz land): each column's surface row and layers by the plan, a straight line between its points #
let nth_i : ([Int], Int) -> Int = fun (xs, i) -> case xs | [] => 0 | x :: rest => if i <= 0 then x else nth_i(rest, i - 1) end;
let len_i : [Int] -> Int = fun xs -> case xs | [] => 0 | _ :: rest => 1 + len_i(rest) end;
let lerp_at : ([Int], Int, Int, Int) -> Int = fun (pts, n, c, step) ->
  let k = float_of_int(c) /. float_of_int(step) in
  let j0 = int_of_float(floor(k)) in
  let j = (if j0 > n - 1 then n - 1 else j0) in
  let j1 = (if j + 1 > n - 1 then n - 1 else j + 1) in
  let f = k -. float_of_int(j) in
  int_of_float(floor(float_of_int(nth_i(pts, j)) *. (1. -. f) +. float_of_int(nth_i(pts, j1)) *. f +. 0.5));
# a run of n tiles of a kind, onto the rest of a column #
let run_of : (Int, Int, [Int]) -> [Int] = fun (kind, n, rest) -> if n <= 0 then rest else kind :: run_of(kind, n - 1, rest);
# a column's layers from row r down: each as thick as the plan says at this column, the last down to the bedrock; none into the last four rows, which are granite #
let layers_from : ([Layer], Int, Int) -> [Int] = fun (ls, c, r) ->
  case ls
  | [] => run_of(7, wh - r, [])
  | l :: rest =>
    let t = (case rest | [] => wh | _ => lerp_at(l.thick, len_i(l.thick), c, 16) end) in
    let room = wh - 4 - r in
    let n = (if t < room then t else room) in
    let n2 = (if n < 0 then 0 else n) in
    run_of(l.kind, n2, layers_from(rest, c, r + n2))
  end;
let column : (Plan, Int, Int) -> [Int] = fun (p, c, s) -> run_of(0, s, layers_from(p.layers, c, s));
let surface_row : (Plan, Int) -> Int = fun (p, c) -> lerp_at(p.surface, len_i(p.surface), c, 8);
# the land's columns, right to left onto the list, so the first column ends at its head #
let land_cols : (Plan, Int, [[Int]], [Int]) -> Land = fun (p, c, cols, tops) ->
  if c < 0 then (cols = cols, top = tops) else
  (let s = surface_row(p, c) in land_cols(p, c - 1, column(p, c, s) :: cols, s :: tops));
let make_land : Plan -> Land = fun p -> land_cols(p, ww - 1, [], []);
# ---- reading and changing a tile #
let nth_col : ([[Int]], Int) -> [Int] = fun (cs, i) -> case cs | [] => [] | x :: rest => if i <= 0 then x else nth_col(rest, i - 1) end;
let tile_at : (Land, Int, Int) -> Int = fun (l, c, r) -> if c < 0 || c >= ww || r >= wh then 7 else if r < 0 then 0 else nth_i(nth_col(l.cols, c), r);
let set_i : ([Int], Int, Int) -> [Int] = fun (xs, i, v) -> case xs | [] => [] | x :: rest => if i <= 0 then v :: rest else x :: set_i(rest, i - 1, v) end;
let set_col : ([[Int]], Int, [Int]) -> [[Int]] = fun (cs, i, v) -> case cs | [] => [] | x :: rest => if i <= 0 then v :: rest else x :: set_col(rest, i - 1, v) end;
let set_tile : (Land, Int, Int, Int) -> Land = fun (l, c, r, v) ->
  if c < 0 || c >= ww || r < 0 || r >= wh then l else
  (cols = set_col(l.cols, c, set_i(nth_col(l.cols, c), r, v)), top = l.top);
let dig_tile : (Land, Int, Int) -> Land = fun (l, c, r) -> set_tile(l, c, r, 0);
# a tile's ground, and its gem (0 none, 1 to 5 a colour), kept 1024 above the bits the rules read #
let mat_of : Int -> Int = fun t -> md(t, 16);
let gem_of : Int -> Int = fun t -> t / 1024;
# ground a gnome digs with no digger, as the page's diggable: soil to shale #
let diggable : (Land, Int, Int) -> Bool = fun (l, c, r) -> let m = mat_of(tile_at(l, c, r)) in m >= 1 && m <= 5;
let places_of : ([Place], Int) -> [Place] = fun (ps, k) -> case ps | [] => [] | q :: rest => if q.kind == k then q :: places_of(rest, k) else places_of(rest, k) end;
# ---- gems in veins (the plan's places of kind 44: v gems in and round each one's box), each where the ground is soil to shale, two rows or more under the land; by the rules' hash, so every world of seed 7 is the same (the page's own die, shared with every earlier part of its build, puts them elsewhere in the same veins) #
let vein_gems : (Land, Place, Int, Int) -> (Land, Int) = fun (l, q, k, n) ->
  if k >= q.v then (l, n) else
  (let h0 = q.x * 31 + q.y * 7 in
   let c = q.x + md(hash(h0, k * 3), q.w + 2) - 1 in
   let r = q.y + md(hash(h0, k * 3 + 1), q.h + 2) - 1 in
   let ok = c >= 0 && c < ww && r < wh - 4 && r > nth_i(l.top, c) + 1 && diggable(l, c, r) && gem_of(tile_at(l, c, r)) == 0 in
   if ok then vein_gems(set_tile(l, c, r, mat_of(tile_at(l, c, r)) + 1024 * (1 + md(hash(h0, k * 3 + 2), 5))), q, k + 1, n + 1)
   else vein_gems(l, q, k + 1, n));
let all_gems : (Land, [Place], Int) -> (Land, Int) = fun (l, qs, n) ->
  case qs | [] => (l, n) | q :: rest => (let (l2, n2) = vein_gems(l, q, 0, n) in all_gems(l2, rest, n2)) end;
# ---- boulders (the plan's places of kind 45): where the tile and the one under it are ground a gnome digs, two rows or more under the land, the tile hollowed for the boulder #
let all_rocks : (Land, [Place], [Rock]) -> (Land, [Rock]) = fun (l, qs, acc) ->
  case qs
  | [] => (l, acc)
  | q :: rest =>
    if q.x >= 0 && q.x < ww && q.y > nth_i(l.top, q.x) + 1 && q.y < wh - 5 && diggable(l, q.x, q.y) && diggable(l, q.x, q.y + 1)
    then all_rocks(set_tile(l, q.x, q.y, 0), rest, (c = q.x, r = q.y, oy = 0., wob = 0 - 1, falling = false) :: acc)
    else all_rocks(l, rest, acc)
  end;
let rock_at : ([Rock], Int, Int) -> Bool = fun (rs, c, r) -> case rs | [] => false | k :: rest => (k.c == c && k.r == r) || rock_at(rest, c, r) end;
# ---- the gnome's window, packed as the rules read it (World.tile): five rows, cy - 3 to cy + 1, each three tiles 512 apart #
let seen : (Land, [Rock], Int, Int) -> Int = fun (l, rs, c, r) -> if rock_at(rs, c, r) then 10 else md(tile_at(l, c, r), 512);
let near_row : (Land, [Rock], Int, Int) -> Int = fun (l, rs, cx, r) -> seen(l, rs, cx - 1, r) + seen(l, rs, cx, r) * 512 + seen(l, rs, cx + 1, r) * 262144;
let near_of : (Land, [Rock], Gnome) -> Near = fun (l, rs, g) ->
  let cx = g.x / 1000 in let cy = (g.y - 1) / 1000 in
  (cx = cx, cy = cy, r0 = near_row(l, rs, cx, cy - 3), r1 = near_row(l, rs, cx, cy - 2), r2 = near_row(l, rs, cx, cy - 1), r3 = near_row(l, rs, cx, cy), r4 = near_row(l, rs, cx, cy + 1));
let pad_of : Keys -> Pad = fun k -> (dx = (if k.right then 1 else 0) - (if k.left then 1 else 0), up = k.up, down = k.down, jump = k.jump, dig = k.dig, dash = k.dash);
# the gnome at the start, as the page puts it: at column 12 and a half, its feet on the land #
let start_gnome : Land -> Gnome = fun l ->
  (x = 12500, y = nth_i(l.top, 12) * 1000, vx = 0, vy = 0, face = 1, ground = true, climb = false, swim = false, under = false, air = 600, gear = false, tool = 0, kit = 0, dc = 0 - 1, dr = 0 - 1, dt = 0, ev = 0);
let new_game : Int -> Game = fun seed ->
  let p = plan(seed) in
  let l0 = make_land(p) in
  let (l1, n) = all_gems(l0, places_of(p.places, 44), 0) in
  let (l2, rs) = all_rocks(l1, places_of(p.places, 45), []) in
  (land = l2, g = start_gnome(l2), rocks = rs, found = 0, total = n, hearts = 5, hurt = 0. -. 10000.);
# the boulders' step (the rules', Boulder.hz): each sees whether the tile under it is open (no ground, no other boulder), the one under that, and the gnome's middle; one falling on the gnome hits it #
let open_at : (Land, [Rock], Int, Int) -> Bool = fun (l, rs, c, r) -> mat_of(tile_at(l, c, r)) == 0 && !rock_at(rs, c, r);
let rocks_step : (Land, [Rock], [Rock], Float, Float, [Rock], Bool) -> ([Rock], Bool) = fun (l, all, rs, gx, gy, acc, hit) ->
  case rs
  | [] => (acc, hit)
  | b :: rest =>
    let o = boulder_step(b, (below = open_at(l, all, b.c, b.r + 1), below2 = open_at(l, all, b.c, b.r + 2), wet = false, gx = gx, gy = gy)) in
    rocks_step(l, all, rest, gx, gy, o.boulder :: acc, hit || o.hit)
  end;
# one step of the world: the gnome's (the rules'), the tile it dug (a gem in it found), the boulders; a boulder's hit costs a heart (none again for 1.5 s), and with none left the gnome wakes up back home #
let world_step : (Game, Keys, Float) -> Game = fun (w, k, now) ->
  let g2 = step(w.g, near_of(w.land, w.rocks, w.g), pad_of(k)) in
  let dug = g2.ev == 1 in
  let gem = (if dug then gem_of(tile_at(w.land, w.g.dc, w.g.dr)) else 0) in
  let l2 = (if dug then dig_tile(w.land, w.g.dc, w.g.dr) else w.land) in
  let (rs, hit) = rocks_step(l2, w.rocks, w.rocks, float_of_int(g2.x) /. 1000., float_of_int(g2.y) /. 1000. -. 0.5, [], false) in
  let hurt_now = hit && now -. w.hurt >. 1500. in
  let hearts = (if hurt_now then w.hearts - 1 else w.hearts) in
  if hearts <= 0 then (land = l2, g = start_gnome(l2), rocks = rs, found = w.found + (if gem > 0 then 1 else 0), total = w.total, hearts = 5, hurt = now)
  else (land = l2, g = g2, rocks = rs, found = w.found + (if gem > 0 then 1 else 0), total = w.total, hearts = hearts, hurt = (if hurt_now then now else w.hurt));
# ---- the view: a window on the world, the camera easing after the gnome #
let u : Float = 28.;
let vw : Float = 952.;
let vh : Float = 560.;
let clampf : (Float, Float, Float) -> Float = fun (v, lo, hi) -> if v <. lo then lo else if v >. hi then hi else v;
let cam_goal_x : Gnome -> Float = fun g -> clampf(float_of_int(g.x) /. 1000. *. u -. vw *. 0.5, 0., float_of_int(ww) *. u -. vw);
let cam_goal_y : Gnome -> Float = fun g -> clampf(float_of_int(g.y) /. 1000. *. u -. vh *. 0.58, 0., float_of_int(wh) *. u -. vh);
# the ground's colours, the rules' own (World.ground) #
let colours : [Int] = [ground(0).color, ground(1).color, ground(2).color, ground(3).color, ground(4).color, ground(5).color, ground(6).color, ground(7).color, ground(8).color, ground(9).color];
let colour_of : Int -> Float = fun k -> float_of_int(nth_i(colours, md(k, 16)));
# a column's tiles from row r0 to r1, drawn: open tiles show the sky (or, under the land, the dug earth's back wall) #
let col_ops : ([Float], [Int], Int, Int, Int, Int) -> [Float] = fun (buf, ts, r, r1, c, s) ->
  case ts
  | [] => buf
  | t :: rest =>
    if r > r1 then buf else
    let x = float_of_int(c) *. u in
    let y = float_of_int(r) *. u in
    let b = (if md(t, 16) == 0 then (if r > s then rect(fill(buf, 0., 4007199.), 0., x, y, u +. 0.5, u +. 0.5) else buf)
      else (let b1 = rect(fill(buf, 0., colour_of(t)), 0., x, y, u +. 0.5, u +. 0.5) in
        let b2 = (if r == s && md(t, 16) == 1 then rect(fill(b1, 0., 5149753.), 0., x, y, u +. 0.5, u *. 0.22) else b1) in
        if gem_of(t) > 0 then gem_ops(b2, gem_of(t), x +. u *. 0.5, y +. u *. 0.5) else b2)) in
    col_ops(b, rest, r + 1, r1, c, s)
  end;
# a gem: a diamond in its colour (the page's GEMS), a white glint #
let gem_colour : Int -> Float = fun k -> if k == 1 then 15680580. else if k == 2 then 2278750. else if k == 3 then 3900150. else if k == 4 then 11032055. else 16096779.;
let gem_ops : ([Float], Int, Float, Float) -> [Float] = fun (buf, k, x, y) ->
  let z = u *. 0.3 in
  let b = fill(buf, 0., gem_colour(k)) in
  let b = mv(b, 0., x, y -. z) in let b = ln(b, 0., x +. z *. 0.85, y) in let b = ln(b, 0., x, y +. z) in let b = ln(b, 0., x -. z *. 0.85, y) in
  let b = w1(w1(b, 0., 9.), 0., 10.) in
  rect(fill(b, 0., 16777215.), 0., x -. z *. 0.3, y -. z *. 0.5, z *. 0.3, z *. 0.3);
# a boulder: a grey stone with a lighter patch, trembling while it wobbles #
let rocks_ops : ([Float], [Rock], Float) -> [Float] = fun (buf, rs, now) ->
  case rs
  | [] => buf
  | k :: rest =>
    let shake = (if k.wob > 0 then sin(now /. 30.) *. u *. 0.04 else 0.) in
    let x = (float_of_int(k.c) +. 0.5) *. u +. shake in
    let y = (float_of_int(k.r) +. k.oy +. 0.5) *. u in
    let b = el(buf, 0., x, y, u *. 0.46, u *. 0.44, 7893356., 0.) in
    rocks_ops(el(b, 0., x -. u *. 0.12, y -. u *. 0.12, u *. 0.18, u *. 0.12, 11051678., 0. -. 0.4), rest, now)
  end;
let drop_i : ([Int], Int) -> [Int] = fun (xs, n) -> if n <= 0 then xs else (case xs | [] => [] | _ :: rest => drop_i(rest, n - 1) end);
let drop_c : ([[Int]], Int) -> [[Int]] = fun (xs, n) -> if n <= 0 then xs else (case xs | [] => [] | _ :: rest => drop_c(rest, n - 1) end);
let cols_ops : ([Float], [[Int]], [Int], Int, Int, Int, Int) -> [Float] = fun (buf, cs, tops, c, c1, r0, r1) ->
  if c > c1 then buf else
  (case cs
   | [] => buf
   | col :: rest =>
     let s = (case tops | [] => 0 | t :: _ => t end) in
     let more = (case tops | [] => [] | _ :: tr => tr end) in
     cols_ops(col_ops(buf, drop_i(col, r0), r0, r1, c, s), rest, more, c + 1, c1, r0, r1)
   end);
# the gnome, Gnome world's own drawing, at its feet; facing the way it goes #
let look : Look = (size = 1., cap = 13382451., capDk = 10027008., brim = 10027008., coat = 3368601., coatDk = 2236962., cuff = 15658734., legFar = 3355443., hair = 15658734., hair2 = 13421772., hairDk = 10066329., brow = 10066329., nose = 2.9, beard = true, dress = false, apron = 0., braids = false, pigtails = false, ponytail = false, fringe = false, lashes = false, freckles = false, striped = false, stripe = 0.);
let gnome_args : (Gnome, Float, Bool) -> GnomeArgs = fun (g, now, moving) ->
  (x = float_of_int(g.x) /. 1000. *. u, y = float_of_int(g.y) /. 1000. *. u -. 0.48 *. u, u = u *. 0.98,
   d = (if moving then (if g.face > 0 then 1 else 3) else 2),
   ready = true, moving = moving, now = now, diving = false, loves = false, lamp = true, cheer = false, swim = false,
   stroke = false, poseT = 0., hasPose = false, tail = false, wag = 0., shod = false, finned = false, pi = 3.14159);
let world_ops : (Game, Model) -> [Float] = fun (w, m) ->
  let l = w.land in let g = w.g in
  let c0 = int_of_float(floor(m.camx /. u)) in
  let c1 = int_of_float(floor((m.camx +. vw) /. u)) + 1 in
  let r0i = int_of_float(floor(m.camy /. u)) in
  let r1i = int_of_float(floor((m.camy +. vh) /. u)) + 1 in
  let r0 = (if r0i < 0 then 0 else r0i) in
  let b = rect(fill([], 0., 9418751.), 0., 0., 0., vw, vh) in
  let b = w1(b, 0., 14.) in
  let b = move(b, 0., neg(m.camx), neg(m.camy)) in
  let b = cols_ops(b, drop_c(l.cols, c0), drop_i(l.top, c0), c0, c1, r0, r1i) in
  let b = rocks_ops(b, w.rocks, m.clock) in
  let b = gnome(gnome_args(g, m.clock, m.moving), look, b, 0.) in
  w1(b, 0., 16.);
let layer = fun ops : [Float] ->
  Html.node("hazel-canvas", [Attr.create("width", "952"), Attr.create("height", "560"), Attr.style([("display", "block")]), Attr.ops_rev(ops)], []);
# ---- the clock: a world step for each 1/60 s of the wall clock, at most 4 a frame #
let with_play : (Model, Play) -> Model = fun (m, p) -> (play = p, keys = m.keys, camx = m.camx, camy = m.camy, clock = m.clock, last = m.last, moving = m.moving);
let with_keys : (Model, Keys) -> Model = fun (m, k) -> (play = m.play, keys = k, camx = m.camx, camy = m.camy, clock = m.clock, last = m.last, moving = m.moving);
let tick1 : (Model, Float) -> Model = fun (m, now) ->
  case m.play
  | Waiting => (let w = new_game(7) in
      (play = Playing(w), keys = m.keys, camx = cam_goal_x(w.g), camy = cam_goal_y(w.g), clock = now, last = m.last, moving = false))
  | Playing(w) =>
    let w2 = world_step(w, m.keys, now) in
    let g2 = w2.g in
    let k = m.keys in
    let k2 = (left = k.left, right = k.right, up = k.up, down = k.down, dig = k.dig, dash = k.dash, jump = false) in
    (play = Playing(w2), keys = k2,
     camx = m.camx +. (cam_goal_x(g2) -. m.camx) *. 0.12, camy = m.camy +. (cam_goal_y(g2) -. m.camy) *. 0.12,
     clock = now, last = m.last, moving = g2.vx > 10 || g2.vx < 0 - 10)
  end;
let step_ms = 1000. /. 60.;
let with_last : (Model, Float) -> Model = fun (m, t) -> (play = m.play, keys = m.keys, camx = m.camx, camy = m.camy, clock = m.clock, last = t, moving = m.moving);
let run_ticks : (Model, Float, Float) -> Model = fun (m, now, n) -> if n <=. 0. then m else run_ticks(tick1(m, now), now, n -. 1.);
let ticks : (Model, Float) -> Model = fun (m, now) ->
  let gap = now -. m.last in
  if m.last <=. 0. || gap >. 250. || gap <. 0. then with_last(tick1(m, now), now) else
  let n = floor(gap /. step_ms) in
  if n <. 1. then m else with_last(run_ticks(m, now, (if n >. 4. then 4. else n)), m.last +. n *. step_ms);
# the keys, as the game has them: arrows or WASD, Z up too, X dig, Shift dash #
let key_set : (Keys, String, Bool) -> Keys = fun (k, key, on) ->
  if key == "ArrowLeft" || key == "a" then (left = on, right = k.right, up = k.up, down = k.down, dig = k.dig, dash = k.dash, jump = k.jump)
  else if key == "ArrowRight" || key == "d" then (left = k.left, right = on, up = k.up, down = k.down, dig = k.dig, dash = k.dash, jump = k.jump)
  else if key == "ArrowUp" || key == "w" || key == "z" then (left = k.left, right = k.right, up = on, down = k.down, dig = k.dig, dash = k.dash, jump = k.jump || (on && !k.up))
  else if key == "ArrowDown" || key == "s" then (left = k.left, right = k.right, up = k.up, down = on, dig = k.dig, dash = k.dash, jump = k.jump)
  else if key == "x" then (left = k.left, right = k.right, up = k.up, down = k.down, dig = on, dash = k.dash, jump = k.jump)
  else if key == "Shift" then (left = k.left, right = k.right, up = k.up, down = k.down, dig = k.dig, dash = on, jump = k.jump)
  else k;
let subs = fun _m : Model -> Sub.animation_frame_clock(fun t -> Tick(t));
let update = fun m : Model -> fun a : Action ->
  case a
  | Tick(now) => Pure(ticks(m, now))
  | KeyDown(k) => Pure(with_keys(m, key_set(m.keys, k, true)))
  | KeyUp(k) => Pure(with_keys(m, key_set(m.keys, k, false)))
  end;
let hearts_text : Int -> String = fun n -> if n <= 0 then "" else "❤️" ++ hearts_text(n - 1);
let view = fun m : Model -> Pure(
  Html.div([Attr.create("tabindex", "0"), Attr.title("click, then: arrows (or WASD) to run, climb and jump, X to dig, Shift to dash"),
            Attr.style([("font-family", "system-ui, sans-serif"), ("outline", "none")]),
            Attr.on_key_down(fun (e : Attr.KeyEvent) -> KeyDown(e.key)),
            Attr.on_key_up(fun (e : Attr.KeyEvent) -> KeyUp(e.key))], [
    (case m.play
     | Waiting => Html.div([Attr.style([("width", "952px"), ("height", "560px"), ("background", "#8fb7ff")])], [Html.text("Gnome World: making level 1")])
     | Playing(w) => Html.div([], [layer(world_ops(w, m)),
         Html.div([Attr.style([("padding", "4px 2px"), ("font-size", "15px")])], [Html.text("💎 " ++ string_of_int(w.found) ++ " / " ++ string_of_int(w.total) ++ "    " ++ hearts_text(w.hearts))])])
     end)
  ]));
let expand = Functional(fun m : Model -> case m.play | Waiting => (x = 0., y = 0., gems = 0., hearts = 5.) | Playing(w) => (x = float_of_int(w.g.x) /. 1000., y = float_of_int(w.g.y) /. 1000., gems = float_of_int(w.found), hearts = float_of_int(w.hearts)) end);
let shape = Block(140, 36)
'''

head = ("# Gnome World (^ticket(1018)): Gnome world's rules as a livelit, its model #\n"
        "# foreign. Level 1's land from the world's plan, the gnome's step by the #\n"
        "# rules, digging, gems and falling boulders, a camera that scrolls after it #\n"
        "# Click the world, then: arrows or WASD, X to dig, Shift to dash #\n")
use = ("# The game, its model foreign, under this key #\n"
       "let foreign = fun (key : String, snapshot) -> snapshot in\n"
       "let world = ^^livelit(^world(foreign(\"b1e4a7c2-9d3f-4e18-a6b5-2c7f0e1d1018\", "
       "(play = Waiting, keys = (left = false, right = false, up = false, down = false, dig = false, dash = false, jump = false), camx = 0., camy = 0., clock = 0., last = 0., moving = false)))) in\nworld\n")
outer_types = ("# The world's tiles kept in columns, each column its 208 tiles top down, so a dig makes one column again; and each column's surface row #\n"
  "type Land = (cols = [[Int]], top = [Int]) in\n"
  "# The keys held, and whether up was pressed since the last step (a jump) #\n"
  "type Keys = (left = Bool, right = Bool, up = Bool, down = Bool, dig = Bool, dash = Bool, jump = Bool) in\n"
  "# A boulder, as the rules step it (Boulder.hz): its tile, how far it has fallen into the next, its wobble, whether it falls #\n"
  "type Rock = (c = Int, r = Int, oy = Float, wob = Int, falling = Bool) in\n"
  "# The game: the land, the gnome, the boulders, the gems found and how many there are, the hearts and when the gnome was last hurt #\n"
  "type Game = (land = Land, g = Gnome, rocks = [Rock], found = Int, total = Int, hearts = Int, hurt = Float) in\n"
  "# A world waiting to be made at its first step, or being played #\n"
  "type Play = + Waiting + Playing(Game) in\n")
out = (head + "\n".join(gtypes) + "\n" + rules_pre + "\n" + outer_types + "\nlet ^world = {\n" + indent(world) + "\n" + indent(boulder) + "\n" + indent(gnome) + "\n" + indent(GLUE) + "\n} in\n\n" + use)
open(sys.argv[1], "w").write(out)
print(len(out.split("\n")), "lines")
