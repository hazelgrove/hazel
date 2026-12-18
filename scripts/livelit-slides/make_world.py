#!/usr/bin/env python3
"""(^ticket(1018)) The Gnome World slide: Gnome world (hazeljs-examples world, its Hazel rules) as a user-defined livelit, its
model foreign, drawn on a <hazel-canvas>. Bit by bit (Matthew, 2026-12-12): level 1 only (seed 7); digging, gems and falling
boulders; trees with ladders, platforms and tree houses; other gnomes, birds and squirrels; the magic carpet from the start;
a HUD with the minimap. Out: levels 2 and 3, power-ups, beavers, weather, wind, music. (12-14) The water in the ground, behind
Q: Water.hz's pure passes over the awake blocks near the gnome, as the page's waterPasses steps them (off, the slide as before).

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
folk = open(f"{EX}/world/rules/Folk.hz").read().rstrip()
if not folk.endswith(";"): folk += ";"
bird = open(f"{EX}/world/rules/Bird.hz").read().rstrip().replace("let step :", "let bird_step :", 1).replace("let swim :", "let bird_swim :", 1)
if not bird.endswith(";"): bird += ";"
fly = open(f"{EX}/world/rules/Fly.hz").read().rstrip().replace("let step :", "let fly_step :", 1)
if not fly.endswith(";"): fly += ";"
boulder = open(f"{EX}/world/rules/Boulder.hz").read().rstrip().replace("let step :", "let boulder_step :", 1)
if not boulder.endswith(";"): boulder += ";"
# (water, 12-14) the water's two passes, pure (rules/Water.hz down and across); its f32 constant handed in as an Int, past six digits
water = (open(f"{EX}/world/rules/Water.hz").read().rstrip().replace("536870913.", "float_of_int(536870913)")
         .replace("let down :", "let water_down :", 1).replace("let across :", "let water_across :", 1))   # (the page's names for them, h.water_down; Fly and World have a down of their own)
if not water.endswith(";"): water += ";"
gnome = subprocess.run([sys.executable, os.path.join(HERE, "make_ops.py"), "Gnome"], capture_output=True, text=True, check=True).stdout.rstrip()
if not gnome.endswith(";"): gnome += ";"
def indent(t): return "\n".join(("  " + l) if l.strip() else l for l in t.rstrip().split("\n"))

GLUE = r'''
# ---- The slide's part (^ticket(1018), bit 1): the land, the gnome, the camera ---- #
# The world's size, as the rules have it: 896 tiles across, 208 down #
let ww : Int = 896;
let wh : Int = 208;
# A tile as the rules read it in the gnome's window (World.tile): what is there (0 open, 1 to 7 ground, 8 masonry, 9 timber, 10 a boulder, 11 a platform), and later 32 if it can be climbed and 64 times its shape #
type Model = (play = Play, keys = Keys, camx = Float, camy = Float, clock = Float, last = Float, moving = Bool, water = Bool, wcheck = String);
type Action = + Tick(Float) + KeyDown(String) + KeyUp(String);
type Expansion = (x = Float, y = Float, gems = Float, hearts = Float);
let no_keys : Keys = (left = false, right = false, up = false, down = false, dig = false, dash = false, jump = false, ride = false);
let init = Pure((play = Waiting, keys = no_keys, camx = 0., camy = 0., clock = 0., last = 0., moving = false, water = false, wcheck = ""));
# ---- the land, as the page makes it (landJS, world/make/Ground.hz land): each column's surface row and layers by the plan, a straight line between its points #
let nth_i : ([Int], Int) -> Int = fun (xs, i) -> case xs | [] => 0 | x :: rest => if i <= 0 then x else nth_i(rest, i - 1) end;
let len_i : [Int] -> Int = fun xs -> case xs | [] => 0 | _ :: rest => 1 + len_i(rest) end;
let len_p : [(x = Float, y = Float)] -> Int = fun xs -> case xs | [] => 0 | _ :: rest => 1 + len_p(rest) end;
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
let tile_at : (Land, Int, Int) -> Int = fun (l, c, r) -> if c < 0 || c >= ww || r >= wh then 8 else if r < 0 then 0 else nth_i(nth_col(l.cols, c), r);
let set_i : ([Int], Int, Int) -> [Int] = fun (xs, i, v) -> case xs | [] => [] | x :: rest => if i <= 0 then v :: rest else x :: set_i(rest, i - 1, v) end;
let set_col : ([[Int]], Int, [Int]) -> [[Int]] = fun (cs, i, v) -> case cs | [] => [] | x :: rest => if i <= 0 then v :: rest else x :: set_col(rest, i - 1, v) end;
let set_tile : (Land, Int, Int, Int) -> Land = fun (l, c, r, v) ->
  if c < 0 || c >= ww || r < 0 || r >= wh then l else
  (cols = set_col(l.cols, c, set_i(nth_col(l.cols, c), r, v)), top = l.top);
# a dug tile is open, and climbable, as the page's dug background (the gnome climbs a shaft it dug) #
let dig_tile : (Land, Int, Int) -> Land = fun (l, c, r) -> set_tile(l, c, r, 32);
# a tile's ground, and its gem (0 none, 1 to 5 a colour), kept 1024 above the bits the rules read #
let mat_of : Int -> Int = fun t -> md(t, 16);
let gem_of : Int -> Int = fun t -> md(t / 1024, 8);
# a tile's fixture, kept 8192 above (as the page's fix): 1 a ladder, 2 a platform, 3 a stair, 4 a rope bridge #
let fix_of : Int -> Int = fun t -> t / 8192;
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
    then all_rocks(set_tile(l, q.x, q.y, 32), rest, (c = q.x, r = q.y, oy = 0., wob = 0 - 1, falling = false) :: acc)
    else all_rocks(l, rest, acc)
  end;
# ---- the great trees (the plan's places of kind 30, and 31 the stair tree), as the page's greatTree makes them: the trunk's ladder (the stair tree's, a stair three wide) up to its highest limb; each limb's platform; a limb with a bridge (where there is room) its rope bridge across to a tall tree of its own, a platform round that one, and a house on it; a house or a bird's or squirrel's house at each limb's end #
let fix_set : (Land, Int, Int, Int, Bool) -> Land = fun (l, c, r, v, over) ->
  if c < 0 || c >= ww || r < 0 || r >= wh then l else
  (let t = tile_at(l, c, r) in if mat_of(t) == 0 && (over || fix_of(t) == 0) then set_tile(l, c, r, v) else l);
let ladder_rows : (Land, Int, Int, Int, Int) -> Land = fun (l, c, r, r1, v) -> if r >= r1 then l else ladder_rows(fix_set(l, c, r, v, true), c, r + 1, r1, v);
let span : (Land, Int, Int, Int, Int, Int, Int, Bool) -> Land = fun (l, x, side, k, k1, row, v, over) ->
  if k > k1 then l else span(fix_set(l, x + side * k, row, v, over), x, side, k + 1, k1, row, v, over);
let highest : ([Limb], Int) -> Int = fun (ls, m) -> case ls | [] => m | b :: rest => highest(rest, if b.y > m then b.y else m) end;
let ladder : Int = 32 + 8192;
let stair : Int = 32 + 8192 * 3;
let plat : Int = 11 + 8192 * 2;
let bridge : Int = 11 + 8192 * 4;
let limbs_make : (Land, Place, Int, Int, [Limb], [Trunk], [Bough], [House]) -> (Land, [Trunk], [Bough], [House]) = fun (l, q, foot, half, ls, ts, bs, hs) ->
  case ls
  | [] => (l, ts, bs, hs)
  | b :: rest =>
    let row = foot - b.y in
    let l1 = span(l, q.x, b.side, half, half + b.len, row, plat, false) in
    let hs1 = (if b.house >= 0 && b.house < 100 then (style = b.house, x = float_of_int(q.x) +. float_of_int(b.side) *. (float_of_int(half + b.len) -. 1.6), row = row, side = b.side, small = false) :: hs
      else if b.house >= 100 then (style = b.house, x = float_of_int(q.x) +. float_of_int(b.side) *. (float_of_int(half + b.len) -. 0.6), row = row, side = b.side, small = true) :: hs
      else hs) in
    let cx = q.x + b.side * (half + b.len + 8) in
    let bs1 = (x = q.x, row = row, side = b.side, len = b.len, half = half) :: bs in
    if b.bridge && cx > 3 && cx < ww - 4 then
      (let l2 = span(l1, q.x, b.side, half + b.len + 1, half + b.len + 6, row, bridge, true) in
       let l3 = span(l2, cx - 2, 1, 0, 4, row, plat, true) in
       limbs_make(l3, q, foot, half, rest, (x = cx, foot = nth_i(l.top, cx), h = b.y + 6, half = 0, great = false) :: ts, bs1,
         (style = md(q.v + b.y, 16), x = float_of_int(cx), row = row, side = b.side, small = false) :: hs1))
    else limbs_make(l1, q, foot, half, rest, ts, bs1, hs1)
  end;
let great_one : (Land, Place, [Trunk], [Bough], [House]) -> (Land, [Trunk], [Bough], [House]) = fun (l, q, ts, bs, hs) ->
  if q.x < 2 || q.x >= ww - 2 then (l, ts, bs, hs) else
  (let foot = nth_i(l.top, q.x) in
   let ls = limbs(q.kind, q.h, q.v) in
   let half = (if q.kind == 31 then 2 else 1) in
   let top = foot - highest(ls, 0) - 1 in
   let l1 = (if q.kind == 31 then ladder_rows(ladder_rows(ladder_rows(l, q.x - 1, top, foot, stair), q.x, top, foot, stair), q.x + 1, top, foot, stair) else ladder_rows(l, q.x, top, foot, ladder)) in
   limbs_make(l1, q, foot, half, ls, (x = q.x, foot = foot, h = q.h, half = half, great = true) :: ts, bs, hs));
let all_greats : (Land, [Place], [Trunk], [Bough], [House]) -> (Land, [Trunk], [Bough], [House]) = fun (l, qs, ts, bs, hs) ->
  case qs | [] => (l, ts, bs, hs) | q :: rest => (let (l2, ts2, bs2, hs2) = great_one(l, q, ts, bs, hs) in all_greats(l2, rest, ts2, bs2, hs2)) end;
# the plain trees (the plan's places of kind 50), drawn #
let plain_trees : (Land, [Place], [Trunk]) -> [Trunk] = fun (l, qs, ts) ->
  case qs | [] => ts | q :: rest => plain_trees(l, rest, if q.x >= 0 && q.x < ww then (x = q.x, foot = nth_i(l.top, q.x), h = q.h, half = 0, great = false) :: ts else ts) end;
# ---- the villagers: one in each tree house, walking its platform #
let folk_of : ([House], [Bough], Int, [Folk]) -> [Folk] = fun (hs, bs, k, acc) ->
  case hs
  | [] => acc
  | h :: rest =>
    if h.small then folk_of(rest, bs, k, acc) else
    (let a = h.x -. 2.5 in let b = h.x +. 2.5 in
     folk_of(rest, bs, k + 1, (v = (x = h.x +. 0.5, y = float_of_int(h.row), face = 1., mode = 0., timer = 0., to = h.x, step = 0., busy = false, fresh = true), a = a, b = b, look = k) :: acc))
  end;
# ---- the perches: the top of each tree's crown, and a few along it #
let perches_of : ([Trunk], Int, [Perch]) -> [Perch] = fun (ts, i, acc) ->
  case ts
  | [] => acc
  | t :: rest =>
    let cx = float_of_int(t.x) +. 0.5 in
    let top = float_of_int(t.foot - t.h) in
    let w = (if t.great then 4. else 1.) in
    perches_of(rest, i + 3, (i = i, x = cx, y = top +. 0.2) :: (i = i + 1, x = cx -. w, y = top +. 0.9) :: (i = i + 2, x = cx +. w, y = top +. 0.9) :: acc)
  end;
# ---- the songbirds: a few by each tree, on the ground by it, at home there #
let birds_of : (Land, [Trunk], Int, [Bird]) -> [Bird] = fun (l, ts, k, acc) ->
  case ts
  | [] => acc
  | t :: rest =>
    if md(k, 3) != 0 then birds_of(l, rest, k + 1, acc) else
    (let x = float_of_int(t.x) +. 1.5 +. float_of_int(md(hash(t.x, k), 3)) in
     let c = int_of_float(floor(x)) in
     birds_of(l, rest, k + 1, (jay = md(k, 2) == 0, x = x, y = float_of_int(nth_i(l.top, c)), mode = 0, face = 1, wait = 30 + md(hash(t.x, k + 1), 90), peck = 0, home = x, hashome = true, perch = 0 - 1,
       hop = (on = false, x0 = x, x1 = x, t = 0.), fly = (x0 = x, y0 = 0., x1 = x, y1 = 0., t = 0., dur = 1., next = 0)) :: acc))
  end;
# ---- the squirrels' graph: up each great tree's trunk a point every three rows, out along each limb three points; a squirrel to each great tree #
let trunk_pts : (Trunk, Int, Int, [(x = Float, y = Float)], [Edge]) -> ([(x = Float, y = Float)], [Edge], Int) = fun (t, k, base, ps, es) ->
  let y = t.foot - 2 - 3 * k in
  if y < t.foot - t.h + 3 then (ps, es, k) else
  trunk_pts(t, k + 1, base, (x = float_of_int(t.x) +. 0.5, y = float_of_int(y)) :: ps, if k > 0 then (a = base + k - 1, b = base + k) :: es else es);
let limb_pts : (Trunk, [Bough], Int, Int, Int, [(x = Float, y = Float)], [Edge]) -> ([(x = Float, y = Float)], [Edge], Int) = fun (t, bs, base, nk, n, ps, es) ->
  case bs
  | [] => (ps, es, n)
  | b :: rest =>
    if b.x != t.x then limb_pts(t, rest, base, nk, n, ps, es) else
    (let j0 = (t.foot - 2 - b.row) / 3 in let j = (if j0 < 0 then 0 else if j0 > nk - 1 then nk - 1 else j0) in
     let cx = float_of_int(t.x) +. 0.5 in let sd = float_of_int(b.side) in let y = float_of_int(b.row) in
     let p1 = (x = cx +. sd *. float_of_int(b.half + 1), y = y) in
     let p2 = (x = cx +. sd *. (float_of_int(b.half) +. float_of_int(b.len) *. 0.5), y = y) in
     let p3 = (x = cx +. sd *. float_of_int(b.half + b.len), y = y) in
     limb_pts(t, rest, base, nk, n + 3, p3 :: p2 :: p1 :: ps, (a = base + j, b = n) :: (a = n, b = n + 1) :: (a = n + 1, b = n + 2) :: es))
  end;
let graph_of : ([Trunk], [Bough], Int, [(x = Float, y = Float)], [Edge], [Squirrel]) -> ([(x = Float, y = Float)], [Edge], [Squirrel]) = fun (ts, bs, n, ps, es, qs) ->
  case ts
  | [] => (ps, es, qs)
  | t :: rest =>
    if !t.great then graph_of(rest, bs, n, ps, es, qs) else
    (let (ps1, es1, nk) = trunk_pts(t, 0, n, ps, es) in
     if nk < 2 then graph_of(rest, bs, n + nk, ps1, es1, qs) else
     (let (ps2, es2, n2) = limb_pts(t, bs, n, nk, n + nk, ps1, es1) in
      let start = float_of_int(n + 1) in
      graph_of(rest, bs, n2, ps2, es2, (at = start, to = start, prev = 0. -. 1., f = 0., wait = 60., sat = false, acorn = false, scared = false, scold = false) :: qs)))
  end;
let nbrs_of : ([Edge], Int) -> [Float] = fun (es, i) -> case es | [] => [] | e :: rest => (if e.a == i then float_of_int(e.b) :: nbrs_of(rest, i) else if e.b == i then float_of_int(e.a) :: nbrs_of(rest, i) else nbrs_of(rest, i)) end;
let rev_p : ([(x = Float, y = Float)], [(x = Float, y = Float)]) -> [(x = Float, y = Float)] = fun (xs, acc) -> case xs | [] => acc | x :: rest => rev_p(rest, x :: acc) end;
let rev_c : ([[(x = Float, y = Float)]], [[(x = Float, y = Float)]]) -> [[(x = Float, y = Float)]] = fun (xs, acc) -> case xs | [] => acc | x :: rest => rev_c(rest, x :: acc) end;
let rev_n : ([[Float]], [[Float]]) -> [[Float]] = fun (xs, acc) -> case xs | [] => acc | x :: rest => rev_n(rest, x :: acc) end;
let rev_nn : ([[[Float]]], [[[Float]]]) -> [[[Float]]] = fun (xs, acc) -> case xs | [] => acc | x :: rest => rev_nn(rest, x :: acc) end;
let chunk_p : ([(x = Float, y = Float)], Int, [(x = Float, y = Float)], [[(x = Float, y = Float)]]) -> [[(x = Float, y = Float)]] = fun (xs, k, cur, acc) ->
  case xs
  | [] => (case cur | [] => rev_c(acc, []) | _ => rev_c(rev_p(cur, []) :: acc, []) end)
  | x :: rest => if k == 32 then chunk_p(rest, 1, [x], rev_p(cur, []) :: acc) else chunk_p(rest, k + 1, x :: cur, acc)
  end;
let nbs_chunks : ([Edge], Int, Int, Int, [[Float]], [[[Float]]]) -> [[[Float]]] = fun (es, i, n, k, cur, acc) ->
  if i >= n then (let last = (case cur | [] => acc | _ => rev_n(cur, []) :: acc end) in rev_nn(last, []))
  else if k == 32 then nbs_chunks(es, i + 1, n, 1, [nbrs_of(es, i)], rev_n(cur, []) :: acc)
  else nbs_chunks(es, i + 1, n, k + 1, nbrs_of(es, i) :: cur, acc);
let limbs_graph : ([Trunk], [Bough]) -> (Limbs, [Squirrel]) = fun (ts, bs) ->
  let (ps, es, qs) = graph_of(ts, bs, 0, [], [], []) in
  let pts = rev_p(ps, []) in
  let n = len_p(pts) in
  ((pts = chunk_p(pts, 0, [], []), nbs = nbs_chunks(es, 0, n, 0, [], [])), qs);
let rock_at : ([Rock], Int, Int) -> Bool = fun (rs, c, r) -> case rs | [] => false | k :: rest => (k.c == c && k.r == r) || rock_at(rest, c, r) end;
# ---- the water (12-14): Gnome world's water in the ground, its two passes Water.hz's own (down and across, pure), stepped as the page's waterPasses steps them: down from the bottom row up, then across in the way the pass goes (it turns each step), only the blocks of eight tiles square that are awake (water moved in them, more than a thousandth of a tile, in the last 90 steps; all of them for 300 steps once made), and of those (the slide's bound, not the page's) only the blocks near the gnome: 18 columns each side, 12 rows over it and 10 under. Off until Q; made from the plan when first turned on #
let wmat : Int -> Int = fun t -> let m = md(t, 16) in if m >= 10 then 0 else m;
let wnth : ([Float], Int) -> Float = fun (xs, i) -> case xs | [] => 0. | x :: rest => if i <= 0 then x else wnth(rest, i - 1) end;
let wgr : (Int -> Float) -> [Float] = fun f -> [f(0), f(1), f(2), f(3), f(4), f(5), f(6), f(7), f(8), f(9)];
# each ground's pores, flow and cling (the rules' World.ground), as the page keeps them: 32-bit floats #
let wpores : [Float] = wgr(fun k -> f32(float_of_int(ground(k).pores) /. 100.));
let wflow : [Float] = wgr(fun k -> f32(float_of_int(ground(k).flow) /. 1000.));
let wcling : [Float] = wgr(fun k -> f32(float_of_int(ground(k).cling) /. 100.));
let wdrop_i : ([Int], Int) -> [Int] = fun (xs, n) -> if n <= 0 then xs else (case xs | [] => [] | _ :: rest => wdrop_i(rest, n - 1) end);
let wdrop_c : ([[Int]], Int) -> [[Int]] = fun (xs, n) -> if n <= 0 then xs else (case xs | [] => [] | _ :: rest => wdrop_c(rest, n - 1) end);
let take_i : ([Int], Int) -> [Int] = fun (xs, n) -> if n <= 0 then [] else (case xs | [] => [] | x :: rest => x :: take_i(rest, n - 1) end);
let take_c : ([[Int]], Int) -> [[Int]] = fun (xs, n) -> if n <= 0 then [] else (case xs | [] => [] | x :: rest => x :: take_c(rest, n - 1) end);
let take_f : ([Float], Int) -> [Float] = fun (xs, n) -> if n <= 0 then [] else (case xs | [] => [] | x :: rest => x :: take_f(rest, n - 1) end);
let drop_f : ([Float], Int) -> [Float] = fun (xs, n) -> if n <= 0 then xs else (case xs | [] => [] | _ :: rest => drop_f(rest, n - 1) end);
let take_fc : ([[Float]], Int) -> [[Float]] = fun (xs, n) -> if n <= 0 then [] else (case xs | [] => [] | x :: rest => x :: take_fc(rest, n - 1) end);
let drop_fc : ([[Float]], Int) -> [[Float]] = fun (xs, n) -> if n <= 0 then xs else (case xs | [] => [] | _ :: rest => drop_fc(rest, n - 1) end);
let app_ff : ([Float], [Float]) -> [Float] = fun (xs, ys) -> case xs | [] => ys | x :: rest => x :: app_ff(rest, ys) end;
let nth_fc : ([[Float]], Int) -> [Float] = fun (cs, i) -> case cs | [] => [] | x :: rest => if i <= 0 then x else nth_fc(rest, i - 1) end;
let wat_at : ([[Float]], Int, Int) -> Float = fun (wc, c, r) -> if c < 0 || c >= ww || r < 0 || r >= wh then 0. else wnth(nth_fc(wc, c), r);
let set_fi : ([Float], Int, Float) -> [Float] = fun (xs, i, v) -> case xs | [] => [] | x :: rest => if i <= 0 then v :: rest else x :: set_fi(rest, i - 1, v) end;
let set_fc : ([[Float]], Int, Int, Float) -> [[Float]] = fun (cs, c, r, v) -> case cs | [] => [] | x :: rest => if c <= 0 then set_fi(x, r, v) :: rest else x :: set_fc(rest, c - 1, r, v) end;
# ---- the water as the page makes it for the level (wetJS): under the plan's water table, the ground full and open tiles under the land full; over it, damp (sand less so) #
let lerp_f : ([Int], Int, Int, Int) -> Float = fun (pts, n, c, step) ->
  let k = float_of_int(c) /. float_of_int(step) in
  let j0 = int_of_float(floor(k)) in
  let j = (if j0 > n - 1 then n - 1 else j0) in
  let j1 = (if j + 1 > n - 1 then n - 1 else j + 1) in
  let f = k -. float_of_int(j) in
  float_of_int(nth_i(pts, j)) *. (1. -. f) +. float_of_int(nth_i(pts, j1)) *. f;
let w_damp : Float = f32(0.3);
let w_sand : Float = f32(0.15);
let wet_col : ([Int], Int, Float, Int) -> [Float] = fun (ts, r, t, s) ->
  case ts
  | [] => []
  | x :: rest =>
    let m = wmat(x) in
    let rf = float_of_int(r) in
    let w = (if m == 0 then (if rf >=. t && r > s then 1. else 0.)
      else if wnth(wpores, m) >. 0. then (if rf >=. t then 1. else if r < s + 1 then w_damp else if m == 3 then w_sand else w_damp)
      else 0.) in
    w :: wet_col(rest, r + 1, t, s)
  end;
let wet_cols : ([[Int]], [Int], [Int], Int, Int) -> [[Float]] = fun (cs, tops, table, nt, c) ->
  case cs
  | [] => []
  | col :: rest => (case tops | [] => [] | s :: more => wet_col(col, 0, lerp_f(table, nt, c, 16), s) :: wet_cols(rest, more, table, nt, c + 1) end)
  end;
# ---- the roots under each tree (the page's, as it makes them when its rules are not compiled): down a third of its height (a great tree's 0.7 of it), at most 14, spreading a tile each three rows; 2 by the trunk, 1 farther, at most 3; water goes down them faster #
let root_add : ([Trunk], Int, Int) -> Int = fun (ts, c, r) ->
  case ts
  | [] => 0
  | t :: rest =>
    let h = (if t.great then float_of_int(t.h) *. 0.7 else float_of_int(t.h)) in
    let deep0 = int_of_float(floor(h *. 0.3 +. 0.5)) in
    let deep = (if deep0 > 14 then 14 else deep0) in
    let s = t.foot in
    let spread = 1 + (r - s) / 3 in
    let d = (if c > t.x then c - t.x else t.x - c) in
    (if r >= s && r < s + deep && r < wh - 4 && d <= spread then (if d <= 1 then 2 else 1) else 0) + root_add(rest, c, r)
  end;
let zcol : [Int] = run_of(0, wh, []);
let root_col : ([Int], [Trunk], Int, Int) -> [Int] = fun (ts, near, c, r) ->
  case ts
  | [] => []
  | x :: rest => (if wnth(wpores, wmat(x)) >. 0. then (let a = root_add(near, c, r) in if a > 3 then 3 else a) else 0) :: root_col(rest, near, c, r + 1)
  end;
let trunks_near : ([Trunk], Int, [Trunk]) -> [Trunk] = fun (ts, c, acc) ->
  case ts | [] => acc | t :: rest => trunks_near(rest, c, if t.x - c <= 5 && c - t.x <= 5 then t :: acc else acc) end;
let root_cols : ([[Int]], [Trunk], Int) -> [[Int]] = fun (cs, ts, c) ->
  case cs
  | [] => []
  | col :: rest => (let near = trunks_near(ts, c, []) in (case near | [] => zcol | _ => root_col(col, near, c, 0) end)) :: root_cols(rest, ts, c + 1)
  end;
let run_cols : ([Int], Int) -> [[Int]] = fun (col, n) -> if n <= 0 then [] else col :: run_cols(col, n - 1);
let min_top : ([Int], Int) -> Int = fun (ts, m) -> case ts | [] => m | t :: rest => min_top(rest, if t < m then t else m) end;
let no_water : WaterSt = (wat = [], roots = [], wake = [], from = 0, sweep = 1, awake = 0, tiles = 0);
let make_water : Game -> WaterSt = fun w ->
  let p = plan(7) in
  let l = w.land in
  let f0 = min_top(l.top, wh) - 3 in
  (wat = wet_cols(l.cols, l.top, p.table, len_i(p.table), 0), roots = root_cols(l.cols, w.trees, 0), wake = run_cols(run_of(w.frame + 300, 26, []), 112),
   from = (if f0 < 0 then 0 else f0), sweep = 1, awake = 0, tiles = 0);
# ---- the blocks' wake: a block row's flags spread over the strip's columns, eight to a block, the column either side of the window's blocks never giving #
let clampi : (Int, Int, Int) -> Int = fun (v, lo, hi) -> if v < lo then lo else if v > hi then hi else v;
let falses : Int -> [Bool] = fun n -> if n <= 0 then [] else false :: falses(n - 1);
let any_b : [Bool] -> Bool = fun xs -> case xs | [] => false | x :: rest => x || any_b(rest) end;
let count_b : [Bool] -> Int = fun xs -> case xs | [] => 0 | x :: rest => (if x then 1 else 0) + count_b(rest) end;
let count_bb : [[Bool]] -> Int = fun xs -> case xs | [] => 0 | x :: rest => count_b(x) + count_bb(rest) end;
let or_b : ([Bool], [Bool]) -> [Bool] = fun (xs, ys) -> case xs | [] => [] | x :: xr => (case ys | [] => [] | y :: yr => (x || y) :: or_b(xr, yr) end) end;
let nth_b : ([Bool], Int) -> Bool = fun (xs, i) -> case xs | [] => false | x :: rest => if i <= 0 then x else nth_b(rest, i - 1) end;
let drop_b : ([Bool], Int) -> [Bool] = fun (xs, n) -> if n <= 0 then xs else (case xs | [] => [] | _ :: rest => drop_b(rest, n - 1) end);
let nth_bb : ([[Bool]], Int) -> [Bool] = fun (xs, i) -> case xs | [] => [] | x :: rest => if i <= 0 then x else nth_bb(rest, i - 1) end;
let rep_b : (Bool, Int, [Bool]) -> [Bool] = fun (b, n, rest) -> if n <= 0 then rest else b :: rep_b(b, n - 1, rest);
let expand8 : ([Bool], [Bool]) -> [Bool] = fun (fl, tail) -> case fl | [] => tail | b :: rest => rep_b(b, 8, expand8(rest, tail)) end;
let spread_all : ([[Bool]], Bool, Bool) -> [[Bool]] = fun (fls, pre, post) ->
  case fls | [] => [] | fl :: rest => (let body = expand8(fl, if post then [false] else []) in if pre then false :: body else body) :: spread_all(rest, pre, post) end;
let map_awake : ([[Int]], Int, Int) -> [Bool] = fun (cols, br, fr) -> case cols | [] => [] | col :: rest => (nth_i(col, br) >= fr) :: map_awake(rest, br, fr) end;
let awake_rows : ([[Int]], Int, Int, Int) -> [[Bool]] = fun (wkw, br, br1, fr) -> if br > br1 then [] else map_awake(wkw, br, fr) :: awake_rows(wkw, br + 1, br1, fr);
# the blocks to wake, by block row: each a flag for the block columns from bcA on #
let acc_f : ([WAcc], Int) -> [Bool] = fun (acc, br) -> case acc | [] => [] | a :: rest => if a.br == br then a.f else acc_f(rest, br) end;
let acc_or : ([WAcc], Int, [Bool]) -> [WAcc] = fun (acc, br, f) ->
  case acc | [] => [(br = br, f = f)] | a :: rest => if a.br == br then (br = br, f = or_b(a.f, f)) :: rest else a :: acc_or(rest, br, f) end;
let wake_col : ([Int], Int, Int, [WAcc], Int) -> [Int] = fun (col, br, j, acc, t) ->
  case col | [] => [] | x :: rest => (if nth_b(acc_f(acc, br), j) then t else x) :: wake_col(rest, br + 1, j, acc, t) end;
let wake_apply : ([[Int]], Int, Int, Int, [WAcc], Int) -> [[Int]] = fun (wk, bc, bcA, wd, acc, t) ->
  case wk
  | [] => []
  | col :: rest => if bc >= bcA + wd then wk else (if bc < bcA then col else wake_col(col, 0, bc - bcA, acc, t)) :: wake_apply(rest, bc + 1, bcA, wd, acc, t)
  end;
# the page's wakeNear: a tile's block, and the one beside, over or under it when the tile is at that edge #
let wake_near : ([[Int]], Int, Int, Int) -> [[Int]] = fun (wk, c, r, t) ->
  let cm = md(c, 8) in let rm = md(r, 8) in let br = r / 8 in
  let acc0 = [(br = br, f = [cm == 0 && c > 0, true, cm == 7 && c + 1 < ww])] in
  let acc1 = (if rm == 0 && r > 0 then acc_or(acc0, br - 1, [false, true, false]) else if rm == 7 && r + 1 < wh then acc_or(acc0, br + 1, [false, true, false]) else acc0) in
  if c < 0 || c >= ww || r < 0 || r >= wh then wk else wake_apply(wk, 0, c / 8 - 1, 3, acc1, t);
# a row's moves as blocks' (any tile, the first column, the last), then its wakes: a block, the one each side of a block whose edge column moved, the one over (or under) where the row is the block's top (or bottom) #
let take_b : ([Bool], Int) -> [Bool] = fun (xs, n) -> if n <= 0 then [] else (case xs | [] => [] | x :: rest => x :: take_b(rest, n - 1) end);
let blk_trip : ([Bool], Int) -> [Trip] = fun (xs, k) -> if k <= 0 then [] else (own = any_b(take_b(xs, 8)), lo = nth_b(xs, 0), hi = nth_b(xs, 7)) :: blk_trip(drop_b(xs, 8), k - 1);
let owns : [Trip] -> [Bool] = fun ts -> case ts | [] => [] | t :: rest => t.own :: owns(rest) end;
let his : [Trip] -> [Bool] = fun ts -> case ts | [] => [] | t :: rest => t.hi :: his(rest) end;
let los : [Trip] -> [Bool] = fun ts -> case ts | [] => [] | t :: rest => t.lo :: los(rest) end;
let app_b : ([Bool], [Bool]) -> [Bool] = fun (xs, ys) -> case xs | [] => ys | x :: rest => x :: app_b(rest, ys) end;
let wake_row : ([Bool], Int, Int, Int, [WAcc]) -> [WAcc] = fun (wv, r, lpad, nb, acc) ->
  if !any_b(wv) then acc else
  (let ts = blk_trip(drop_b(wv, lpad), nb) in
   let own = false :: app_b(owns(ts), [false]) in
   let lat = or_b(or_b(own, false :: false :: his(ts)), app_b(los(ts), [false, false])) in
   let acc1 = acc_or(acc, r / 8, lat) in
   if md(r, 8) == 0 then acc_or(acc1, r / 8 - 1, own) else if md(r, 8) == 7 then acc_or(acc1, r / 8 + 1, own) else acc1);
# the rows' moves, top down: down's and across', and down's in the row over where this row is a block's top (the page's wakeNear(c, r + 1) at a block's bottom edge) #
let wake_pts : ([[Bool]], [[Bool]], Int, [Bool], [Bool], Int, Int, Int, [WAcc]) -> [WAcc] = fun (dms, ams, r, prev, nofl, rb, lpad, nb, acc) ->
  case dms
  | [] => (if md(rb, 8) == 7 then wake_row(prev, rb + 1, lpad, nb, acc) else acc)
  | d :: drest => (case ams | [] => acc | a :: arest =>
      wake_pts(drest, arest, r + 1, d, nofl, rb, lpad, nb, wake_row(or_b(or_b(d, a), (if md(r, 8) == 0 then prev else nofl)), r, lpad, nb, acc)) end)
  end;
# ---- the strip: the window's columns (and the one either side), its rows (and the one under), turned from columns into rows and back #
let heads_f : [[Float]] -> [Float] = fun xs -> case xs | [] => [] | col :: rest => (case col | [] => 0. | x :: _ => x end) :: heads_f(rest) end;
let tails_f : [[Float]] -> [[Float]] = fun xs -> case xs | [] => [] | col :: rest => (case col | [] => [] | _ :: t => t end) :: tails_f(rest) end;
let tr_f : ([[Float]], Int) -> [[Float]] = fun (xs, k) -> if k <= 0 then [] else heads_f(xs) :: tr_f(tails_f(xs), k - 1);
let heads_i : [[Int]] -> [Int] = fun xs -> case xs | [] => [] | col :: rest => (case col | [] => 0 | x :: _ => x end) :: heads_i(rest) end;
let tails_i : [[Int]] -> [[Int]] = fun xs -> case xs | [] => [] | col :: rest => (case col | [] => [] | _ :: t => t end) :: tails_i(rest) end;
let tr_i : ([[Int]], Int) -> [[Int]] = fun (xs, k) -> if k <= 0 then [] else heads_i(xs) :: tr_i(tails_i(xs), k - 1);
let slice_f : ([[Float]], Int, Int) -> [[Float]] = fun (cs, ra, nr) -> case cs | [] => [] | col :: rest => take_f(drop_f(col, ra), nr) :: slice_f(rest, ra, nr) end;
let slice_i : ([[Int]], Int, Int) -> [[Int]] = fun (cs, ra, nr) -> case cs | [] => [] | col :: rest => take_i(wdrop_i(col, ra), nr) :: slice_i(rest, ra, nr) end;
let wmats : [Int] -> [Int] = fun xs -> case xs | [] => [] | x :: rest => wmat(x) :: wmats(rest) end;
let slice_m : ([[Int]], Int, Int) -> [[Int]] = fun (cs, ra, nr) -> case cs | [] => [] | col :: rest => wmats(take_i(wdrop_i(col, ra), nr)) :: slice_m(rest, ra, nr) end;
let mk_rows : ([[Float]], [[Int]], [[Int]], [[Bool]], Int, Int, Int, [Bool]) -> [WRow] = fun (wr, mr, rr, aw, r, br0, rb, nofl) ->
  case wr
  | [] => []
  | w :: wrest => (case mr | [] => [] | m :: mrest => (case rr | [] => [] | rt :: rrest =>
      (r = r, w = w, m = m, rt = rt, gv = (if r > rb then nofl else nth_bb(aw, r / 8 - br0))) :: mk_rows(wrest, mrest, rrest, aw, r + 1, br0, rb, nofl) end) end)
  end;
let rev_wr : ([WRow], [WRow]) -> [WRow] = fun (xs, acc) -> case xs | [] => acc | x :: rest => rev_wr(rest, x :: acc) end;
let rev_bb : ([[Bool]], [[Bool]]) -> [[Bool]] = fun (xs, acc) -> case xs | [] => acc | x :: rest => rev_bb(rest, x :: acc) end;
let ws_of : [WRow] -> [[Float]] = fun xs -> case xs | [] => [] | x :: rest => x.w :: ws_of(rest) end;
# ---- the pass down: each row over the row under it, from the bottom up, Water.down for the row's tiles (a tile whose block sleeps handed in with no pores, so it stays) #
let d_in : ([Float], [Float], [Int], [Int], [Int], [Bool]) -> [DIn] = fun (wa, wb, ma, mb, rt, gv) ->
  case wa | [] => [] | a :: ar => (case wb | [] => [] | b :: br => (case ma | [] => [] | x :: mar => (case mb | [] => [] | y :: mbr => (case rt | [] => [] | q :: rr => (case gv | [] => [] | g :: gr =>
    (wa = a, wb = b, pa = (if g then wnth(wpores, x) else 0.), pb = wnth(wpores, y), fa = wnth(wflow, x), fb = wnth(wflow, y), cl = wnth(wcling, x), root = q) :: d_in(ar, br, mar, mbr, rr, gr)
  end) end) end) end) end) end;
let o_wa : [DOut] -> [Float] = fun xs -> case xs | [] => [] | o :: rest => o.wa :: o_wa(rest) end;
let o_wb : [DOut] -> [Float] = fun xs -> case xs | [] => [] | o :: rest => o.wb :: o_wb(rest) end;
let o_dm : [DOut] -> [Bool] = fun xs -> case xs | [] => [] | o :: rest => o.moved :: o_dm(rest) end;
let down_up : (WRow, [WRow], [WRow], [[Bool]], [Bool]) -> ([WRow], [[Bool]]) = fun (below, above, done, mv, nofl) ->
  case above
  | [] => (below :: done, mv)
  | a :: rest =>
    if !any_b(a.gv) then down_up(a, rest, below :: done, nofl :: mv, nofl)
    else (let out = water_down(d_in(a.w, below.w, a.m, below.m, a.rt, a.gv)) in
      down_up((r = a.r, w = o_wa(out), m = a.m, rt = a.rt, gv = a.gv), rest, (r = below.r, w = o_wb(out), m = below.m, rt = below.rt, gv = below.gv) :: done, o_dm(out) :: mv, nofl))
  end;
# ---- the pass across: each row, Water.across for its tiles in the way the pass goes, a tile held where the one under it has pores and is not full (as the pass down left it) #
let a_in : ([Float], [Int], [Int], [Bool], [Float], [Int]) -> [ACell] = fun (w, m, rt, gv, wb, mb) ->
  case w | [] => [] | a :: ar => (case m | [] => [] | x :: mr => (case rt | [] => [] | q :: rr => (case gv | [] => [] | g :: gr => (case wb | [] => [] | b :: br => (case mb | [] => [] | y :: mbr =>
    (w = a, air = x == 0, p = wnth(wpores, x), f = wnth(wflow, x), root = q, gives = g, held = wnth(wpores, y) >. 0. && b <. 0.98) :: a_in(ar, mr, rr, gr, br, mbr)
  end) end) end) end) end) end;
let rev_ac : ([ACell], [ACell]) -> [ACell] = fun (xs, acc) -> case xs | [] => acc | x :: rest => rev_ac(rest, x :: acc) end;
let rev_ao : ([AOut], [AOut]) -> [AOut] = fun (xs, acc) -> case xs | [] => acc | x :: rest => rev_ao(rest, x :: acc) end;
let o_w : [AOut] -> [Float] = fun xs -> case xs | [] => [] | o :: rest => o.w :: o_w(rest) end;
let o_am : [AOut] -> [Bool] = fun xs -> case xs | [] => [] | o :: rest => o.moved :: o_am(rest) end;
let across_rows : ([WRow], Int, [WRow], [[Bool]], [Bool]) -> ([WRow], [[Bool]]) = fun (rows, sw, done, mv, nofl) ->
  case rows
  | [] => (rev_wr(done, []), rev_bb(mv, []))
  | a :: rest =>
    (case rest
     | [] => (rev_wr(a :: done, []), rev_bb(mv, []))
     | b :: _ =>
       if !any_b(a.gv) then across_rows(rest, sw, a :: done, nofl :: mv, nofl)
       else (let cells = a_in(a.w, a.m, a.rt, a.gv, b.w, b.m) in
         let out = (if sw > 0 then water_across(cells) else rev_ao(water_across(rev_ac(cells, [])), [])) in
         across_rows(rest, sw, (r = a.r, w = o_w(out), m = a.m, rt = a.rt, gv = a.gv) :: done, o_am(out) :: mv, nofl))
     end)
  end;
let splice_cols : ([[Float]], Int, Int, [[Float]], Int, Int) -> [[Float]] = fun (cs, c, cs0, news, ra, nr) ->
  case cs
  | [] => []
  | col :: rest =>
    if c < cs0 then col :: splice_cols(rest, c + 1, cs0, news, ra, nr)
    else (case news | [] => cs | nc :: more => app_ff(take_f(col, ra), app_ff(nc, drop_f(col, ra + nr))) :: splice_cols(rest, c + 1, cs0, more, ra, nr) end)
  end;
# ---- a step of the water: the window's blocks round the gnome's tile (gc, gr); nothing to do when none is awake #
# (water2, 12-14) the passes over a box of blocks, bc0 to bc1 across and br0 to br1 down (the strip: its columns and the one either side, its rows and the one under); awk, the blocks awake near the gnome, for the HUD #
let water_box : (WaterSt, Land, Int, Int, Int, Int, Int, Int, Int) -> WaterSt = fun (ws, l, fr, sw, bc0, bc1, br0, br1, awk) ->
  let ra = (if ws.from > br0 * 8 then ws.from else br0 * 8) in
  let rb = (if br1 * 8 + 7 > wh - 2 then wh - 2 else br1 * 8 + 7) in
  let nb = bc1 - bc0 + 1 in
  let aw0 = awake_rows(take_c(wdrop_c(ws.wake, bc0), nb), br0, br1, fr) in
  if ra > rb then (wat = ws.wat, roots = ws.roots, wake = ws.wake, from = ws.from, sweep = sw, awake = awk, tiles = 0) else
  (let cs0 = (if bc0 > 0 then bc0 * 8 - 1 else 0) in
   let cs1 = (if bc1 < 111 then bc1 * 8 + 8 else ww - 1) in
   let n = cs1 - cs0 + 1 in
   let lpad = bc0 * 8 - cs0 in
   let nr = rb - ra + 2 in
   let nofl = falses(n) in
   let aw = spread_all(aw0, lpad > 0, bc1 < 111) in
   let wrows = tr_f(slice_f(take_fc(drop_fc(ws.wat, cs0), n), ra, nr), nr) in
   let mrows = tr_i(slice_m(take_c(wdrop_c(l.cols, cs0), n), ra, nr), nr) in
   let rrows = tr_i(slice_i(take_c(wdrop_c(ws.roots, cs0), n), ra, nr), nr) in
   let rows = mk_rows(wrows, mrows, rrows, aw, ra, br0, rb, nofl) in
   let (rows2, dms) = (case rev_wr(rows, []) | [] => ([], []) | bot :: above => down_up(bot, above, [], [], nofl) end) in
   let (rows3, ams) = across_rows(rows2, sw, [], [], nofl) in
   let acc = wake_pts(dms, ams, ra, nofl, nofl, rb, lpad, nb, []) in
   let wk2 = (case acc | [] => ws.wake | _ => wake_apply(ws.wake, 0, bc0 - 1, nb + 2, acc, fr + 90) end) in
   (wat = splice_cols(ws.wat, 0, cs0, tr_f(ws_of(rows3), n), ra, nr), roots = ws.roots, wake = wk2, from = ws.from, sweep = sw, awake = awk, tiles = n * (nr - 1)));
# the first and the last true in a list of flags, from index i (0 - 1 if none) #
let first_t : ([Bool], Int) -> Int = fun (xs, i) -> case xs | [] => 0 - 1 | x :: rest => if x then i else first_t(rest, i + 1) end;
let last_t : ([Bool], Int, Int) -> Int = fun (xs, i, best) -> case xs | [] => best | x :: rest => last_t(rest, i + 1, if x then i else best) end;
let any_rows : [[Bool]] -> [Bool] = fun xs -> case xs | [] => [] | x :: rest => any_b(x) :: any_rows(rest) end;
let or_all : ([[Bool]], [Bool]) -> [Bool] = fun (xs, acc) -> case xs | [] => acc | x :: rest => or_all(rest, or_b(acc, x)) end;
# ---- a step of the water: the blocks round the gnome's tile (gc, gr), 18 columns each side, 12 rows over and 10 under; nothing to do when none is awake. (water2) The passes take only the box round the awake ones: a block asleep gives nothing and takes only beside one awake, so the water is the same, tile for tile, as the passes over the whole window (water_step_wide, kept for the check, C) #
let water_window : (Int, Int) -> (bc0 = Int, bc1 = Int, br0 = Int, br1 = Int) = fun (gc, gr) ->
  (bc0 = clampi((gc - 18) / 8, 0, 111), bc1 = clampi((gc + 18) / 8, 0, 111), br0 = clampi((gr - 12) / 8, 0, 25), br1 = clampi((gr + 10) / 8, 0, 25));
let water_still : (WaterSt, Int) -> WaterSt = fun (ws, sw) -> (wat = ws.wat, roots = ws.roots, wake = ws.wake, from = ws.from, sweep = sw, awake = 0, tiles = 0);
let water_step_wide : (WaterSt, Land, Int, Int, Int) -> WaterSt = fun (ws, l, fr, gc, gr) ->
  let sw = 0 - ws.sweep in
  let b = water_window(gc, gr) in
  let aw0 = awake_rows(take_c(wdrop_c(ws.wake, b.bc0), b.bc1 - b.bc0 + 1), b.br0, b.br1, fr) in
  let awk = count_bb(aw0) in
  if awk == 0 then water_still(ws, sw) else water_box(ws, l, fr, sw, b.bc0, b.bc1, b.br0, b.br1, awk);
let water_step : (WaterSt, Land, Int, Int, Int) -> WaterSt = fun (ws, l, fr, gc, gr) ->
  let sw = 0 - ws.sweep in
  let b = water_window(gc, gr) in
  let nb = b.bc1 - b.bc0 + 1 in
  let aw0 = awake_rows(take_c(wdrop_c(ws.wake, b.bc0), nb), b.br0, b.br1, fr) in
  let awk = count_bb(aw0) in
  if awk == 0 then water_still(ws, sw) else
  (let cols = or_all(aw0, falses(nb)) in
   let rows = any_rows(aw0) in
   water_box(ws, l, fr, sw, b.bc0 + first_t(cols, 0), b.bc0 + last_t(cols, 0, 0), b.br0 + first_t(rows, 0), b.br0 + last_t(rows, 0, 0), awk));
# (water2) the check, C: k steps of the water both ways from the same water, the gnome still; the same to the bit, or how many steps differ #
let eq_f : ([Float], [Float]) -> Bool = fun (xs, ys) -> case xs | [] => (case ys | [] => true | _ => false end) | x :: xr => (case ys | [] => false | y :: yr => x ==. y && eq_f(xr, yr) end) end;
let eq_fc : ([[Float]], [[Float]]) -> Bool = fun (xs, ys) -> case xs | [] => (case ys | [] => true | _ => false end) | x :: xr => (case ys | [] => false | y :: yr => eq_f(x, y) && eq_fc(xr, yr) end) end;
let eq_ii : ([Int], [Int]) -> Bool = fun (xs, ys) -> case xs | [] => (case ys | [] => true | _ => false end) | x :: xr => (case ys | [] => false | y :: yr => x == y && eq_ii(xr, yr) end) end;
let eq_ic : ([[Int]], [[Int]]) -> Bool = fun (xs, ys) -> case xs | [] => (case ys | [] => true | _ => false end) | x :: xr => (case ys | [] => false | y :: yr => eq_ii(x, y) && eq_ic(xr, yr) end) end;
let water_check : (WaterSt, WaterSt, Land, Int, Int, Int, Int, Int, Int) -> (steps = Int, bad = Int, tiles = Int) = fun (a, b, l, fr, gc, gr, k, bad, tiles) ->
  if k <= 0 then (steps = 0, bad = bad, tiles = tiles) else
  (let a2 = water_step(a, l, fr, gc, gr) in
   let b2 = water_step_wide(b, l, fr, gc, gr) in
   let same = eq_fc(a2.wat, b2.wat) && eq_ic(a2.wake, b2.wake) && a2.sweep == b2.sweep in
   let o = water_check(a2, b2, l, fr + 1, gc, gr, k - 1, bad + (if same then 0 else 1), tiles + a2.tiles) in
   (steps = o.steps + 1, bad = o.bad, tiles = o.tiles));
# a dug tile keeps the water its pores held, open now, and wakes the water round it (the page's digOut) #
let water_dug : (WaterSt, Land, Int, Int, Int) -> WaterSt = fun (ws, l, c, r, fr) ->
  let w0 = wat_at(ws.wat, c, r) in
  (wat = set_fc(ws.wat, c, r, f32(w0 *. wnth(wpores, wmat(tile_at(l, c, r))))), roots = ws.roots, wake = wake_near(ws.wake, c, r, fr + 90), from = ws.from, sweep = ws.sweep, awake = ws.awake, tiles = ws.tiles);
# ---- the gnome's window, packed as the rules read it (World.tile): five rows, cy - 3 to cy + 1, each three tiles 512 apart #
# (water) an open tile (nothing, a boulder or a platform) with half a tile of water or more, 16 more, as the page's code(c, r); wc the water's columns, [] with the water off #
let seen : (Land, [[Float]], [Rock], Int, Int) -> Int = fun (l, wc, rs, c, r) ->
  let t = (if rock_at(rs, c, r) then 10 else md(tile_at(l, c, r), 512)) in
  case wc | [] => t | _ => (let k = md(t, 16) in if (k == 0 || k == 10 || k == 11) && wat_at(wc, c, r) >=. 0.5 then t + 16 else t) end;
let near_row : (Land, [[Float]], [Rock], Int, Int) -> Int = fun (l, wc, rs, cx, r) -> seen(l, wc, rs, cx - 1, r) + seen(l, wc, rs, cx, r) * 512 + seen(l, wc, rs, cx + 1, r) * 262144;
let near_of : (Land, [[Float]], [Rock], Gnome) -> Near = fun (l, wc, rs, g) ->
  let cx = g.x / 1000 in let cy = (g.y - 1) / 1000 in
  (cx = cx, cy = cy, r0 = near_row(l, wc, rs, cx, cy - 3), r1 = near_row(l, wc, rs, cx, cy - 2), r2 = near_row(l, wc, rs, cx, cy - 1), r3 = near_row(l, wc, rs, cx, cy), r4 = near_row(l, wc, rs, cx, cy + 1));
# the carpet's window: the gnome's, and two columns more each side (e0 to e4: columns cx - 2 and cx + 2, 512 apart), as the page's nearWide #
let near_wide : (Land, [[Float]], [Rock], Gnome) -> (cx = Int, cy = Int, r0 = Int, r1 = Int, r2 = Int, r3 = Int, r4 = Int, e0 = Int, e1 = Int, e2 = Int, e3 = Int, e4 = Int) = fun (l, wc, rs, g) ->
  let n = near_of(l, wc, rs, g) in
  let e : Int -> Int = fun r -> seen(l, wc, rs, n.cx - 2, r) + seen(l, wc, rs, n.cx + 2, r) * 512 in
  (cx = n.cx, cy = n.cy, r0 = n.r0, r1 = n.r1, r2 = n.r2, r3 = n.r3, r4 = n.r4, e0 = e(n.cy - 3), e1 = e(n.cy - 2), e2 = e(n.cy - 1), e3 = e(n.cy), e4 = e(n.cy + 1));
let pad_of : Keys -> Pad = fun k -> (dx = (if k.right then 1 else 0) - (if k.left then 1 else 0), up = k.up, down = k.down, jump = k.jump, dig = k.dig, dash = k.dash);
# the gnome at the start, as the page puts it: at column 12 and a half, its feet on the land #
let start_gnome : Land -> Gnome = fun l ->
  (x = 12500, y = nth_i(l.top, 12) * 1000, vx = 0, vy = 0, face = 1, ground = true, climb = false, swim = false, under = false, air = 600, gear = false, tool = 0, kit = 0, dc = 0 - 1, dr = 0 - 1, dt = 0, ev = 0);
# the minimap's gems still in the ground, as drawing (a dot each): made with the world and again only when a dig finds one, not each frame (a walk of all 186,368 tiles) #
let mm_col : ([Float], [Int], Int, Int) -> [Float] = fun (buf, ts, c, r) ->
  case ts | [] => buf | t :: rest => mm_col((if gem_of(t) > 0 then w5(buf, 0., 5., float_of_int(c) /. 4. -. 0.5, float_of_int(r) /. 4. -. 0.5, 1.5, 1.5) else buf), rest, c, r + 1) end;
let mm_gems : ([Float], [[Int]], Int) -> [Float] = fun (buf, cs, c) ->
  case cs
  | [] => buf
  | col :: rest => mm_gems(mm_col(buf, col, c, 0), rest, c + 1)
  end;
let new_game : Int -> Game = fun seed ->
  let p = plan(seed) in
  let l0 = make_land(p) in
  let (l1, n) = all_gems(l0, places_of(p.places, 44), 0) in
  let (l2, rs) = all_rocks(l1, places_of(p.places, 45), []) in
  let (l3, ts, bs, hs) = all_greats(l2, cat(places_of(p.places, 30), places_of(p.places, 31)), [], [], []) in
  let ts2 = plain_trees(l3, places_of(p.places, 50), ts) in
  let (lg, sq) = limbs_graph(ts2, bs) in
  (mmgems = mm_gems([], l3.cols, 0), squirrels = sq, limbgraph = lg, carpet = (on = false, vx = 0, vy = 0, face = 1), land = l3, g = start_gnome(l3), rocks = rs, found = 0, total = n, hearts = 5, hurt = 0. -. 10000., trees = ts2, boughs = bs, houses = hs,
   folk = folk_of(hs, bs, 0, []), birds = birds_of(l3, ts2, 0, []), perches = perches_of(ts2, 0, []), seed = 12345., frame = 0, wet = no_water);
# the boulders' step (the rules', Boulder.hz): each sees whether the tile under it is open (no ground, no other boulder), the one under that, and the gnome's middle; one falling on the gnome hits it #
let open_at : (Land, [Rock], Int, Int) -> Bool = fun (l, rs, c, r) -> mat_of(tile_at(l, c, r)) == 0 && !rock_at(rs, c, r);
let rocks_step : (Land, [Rock], [Rock], Float, Float, [Rock], Bool) -> ([Rock], Bool) = fun (l, all, rs, gx, gy, acc, hit) ->
  case rs
  | [] => (acc, hit)
  | b :: rest =>
    let o = boulder_step(b, (below = open_at(l, all, b.c, b.r + 1), below2 = open_at(l, all, b.c, b.r + 2), wet = false, gx = gx, gy = gy)) in
    rocks_step(l, all, rest, gx, gy, o.boulder :: acc, hit || o.hit)
  end;
# ---- the creatures' steps, only those near the gnome (forty tiles), as the page steps them only in view #
let folk_step : ([Folk], Float, Float, [Folk]) -> ([Folk], Float) = fun (fs, gx, s0, acc) ->
  case fs
  | [] => (acc, s0)
  | f :: rest =>
    if f.v.x -. gx >. 40. || gx -. f.v.x >. 40. then folk_step(rest, gx, s0, f :: acc) else
    (let o = walk(f.v, f.a, f.b, false, false, 0., [], s0) in
     folk_step(rest, gx, o.s, (v = (x = o.x, y = o.y, face = o.face, mode = o.mode, timer = o.timer, to = o.to, step = o.step, busy = false, fresh = false), a = f.a, b = f.b, look = f.look) :: acc))
  end;
let land_f : (Land, Float) -> Float = fun (l, x) -> let c = int_of_float(floor(x)) in if c < 0 || c >= ww then 0. else float_of_int(nth_i(l.top, c));
let perch_at : ([Perch], Int) -> (ok = Bool, x = Float, y = Float) = fun (ps, i) -> case ps | [] => (ok = false, x = 0., y = 0.) | p :: rest => if p.i == i then (ok = true, x = p.x, y = p.y) else perch_at(rest, i) end;
let perches_near : ([Perch], Float, [Perch]) -> [Perch] = fun (ps, x, acc) -> case ps | [] => acc | p :: rest => perches_near(rest, x, if p.x -. x <. 14. && x -. p.x <. 14. then p :: acc else acc) end;
let r6 : (Int, Int) -> (a = Float, b = Float, c = Float, d = Float, e = Float, f = Float) = fun (fr, k) ->
  let h : Int -> Float = fun j -> float_of_int(hash(fr * 13 + k, j)) /. 1000. in (a = h(1), b = h(2), c = h(3), d = h(4), e = h(5), f = h(6));
let birds_step : (Land, [Bird], [Perch], Float, Float, Int, Int, [Bird]) -> [Bird] = fun (l, bs, ps, gx, gy, fr, k, acc) ->
  case bs
  | [] => acc
  | b :: rest =>
    if b.x -. gx >. 40. || gx -. b.x >. 40. then birds_step(l, rest, ps, gx, gy, fr, k + 1, b :: acc) else
    (let c0 = int_of_float(floor(b.x)) - 1 in
     let w = (at = perch_at(ps, b.perch), homey = land_f(l, b.home), land = land_f(l, b.x), c0 = c0, ww = ww,
       land3 = [land_f(l, float_of_int(c0)), land_f(l, float_of_int(c0 + 1)), land_f(l, float_of_int(c0 + 2))], rivers = [], perches = perches_near(ps, b.x, [])) in
     let o = bird_step(b, (x = gx, y = gy), w, r6(fr, k)) in
     birds_step(l, rest, ps, gx, gy, fr, k + 1, o.bird :: acc))
  end;
let sq_step : ([Squirrel], Limbs, Float, Float, Float, [Squirrel]) -> ([Squirrel], Float) = fun (qs, lg, gx, gy, s0, acc) ->
  case qs
  | [] => (acc, s0)
  | q :: rest =>
    let o = squirrel((at = q.at, to = q.to, prev = q.prev, f = q.f, wait = q.wait, sat = q.sat, acorn = q.acorn), lg.pts, lg.nbs, gx, gy, s0) in
    sq_step(rest, lg, gx, gy, o.s, (at = o.at, to = o.to, prev = o.prev, f = o.f, wait = o.wait, sat = o.sat, acorn = o.acorn, scared = o.scared, scold = o.scold) :: acc)
  end;
# one step of the world: the gnome's (the rules'), the tile it dug (a gem in it found), the boulders; a boulder's hit costs a heart (none again for 1.5 s), and with none left the gnome wakes up back home #
let world_step : (Game, Keys, Float, Bool) -> Game = fun (w, k, now, won) ->
  # the water's columns, for the gnome's window (its 16s: water half a tile or more), with the water on #
  let wc = (if won then w.wet.wat else []) in
  # R: the carpet out (where there is room: the tile at the gnome's middle open) or rolled up, as the page's carpetToggle #
  let g0 = w.g in
  let room = mat_of(tile_at(w.land, g0.x / 1000, (g0.y - 500) / 1000)) == 0 in
  let c0 = (if k.ride then (if w.carpet.on then (on = false, vx = 0, vy = 0, face = w.carpet.face) else if room then (on = true, vx = 0, vy = 0, face = (if g0.face < 0 then 0 - 1 else 1)) else w.carpet) else w.carpet) in
  let lift = k.ride && c0.on && !w.carpet.on && (g0.ground || g0.climb) in
  let g1 = (if lift then (x = g0.x, y = g0.y - 350, vx = 0, vy = 0, face = g0.face, ground = false, climb = false, swim = false, under = false, air = g0.air, gear = g0.gear, tool = g0.tool, kit = g0.kit, dc = 0 - 1, dr = 0 - 1, dt = 0, ev = 0) else g0) in
  let fl = (if c0.on then fly_step(g1, near_wide(w.land, wc, w.rocks, g1), (dx = (if k.right then 1 else 0) - (if k.left then 1 else 0), up = k.up, down = k.down, jump = false, dig = false, dash = k.dash), (vx = c0.vx, vy = c0.vy, face = c0.face)) else (gnome = g1, carpet = (vx = 0, vy = 0, face = c0.face))) in
  let carpet = (on = c0.on, vx = fl.carpet.vx, vy = fl.carpet.vy, face = fl.carpet.face) in
  let g2 = (if c0.on then fl.gnome else step(g1, near_of(w.land, wc, w.rocks, g1), pad_of(k))) in
  let dug = g2.ev == 1 in
  let gem = (if dug then gem_of(tile_at(w.land, w.g.dc, w.g.dr)) else 0) in
  let l2 = (if dug then dig_tile(w.land, w.g.dc, w.g.dr) else w.land) in
  let (rs, hit) = rocks_step(l2, w.rocks, w.rocks, float_of_int(g2.x) /. 1000., float_of_int(g2.y) /. 1000. -. 0.5, [], false) in
  let hurt_now = hit && now -. w.hurt >. 1500. in
  let hearts = (if hurt_now then w.hearts - 1 else w.hearts) in
  let gx = float_of_int(g2.x) /. 1000. in let gy = float_of_int(g2.y) /. 1000. -. 0.5 in
  let (fs, s2) = folk_step(w.folk, gx, w.seed, []) in
  let bs = birds_step(l2, w.birds, w.perches, gx, gy, w.frame, 0, []) in
  let (sqs, s3) = sq_step(w.squirrels, w.limbgraph, gx, gy, s2, []) in
  let mmg = (if gem > 0 then mm_gems([], l2.cols, 0) else w.mmgems) in
  # the water's step, with the water on (and made): the tile dug keeps its water and wakes it; then the passes round the gnome #
  let ws1 = (if won then (case w.wet.wat | [] => w.wet | _ => (let wd = (if dug then water_dug(w.wet, w.land, w.g.dc, w.g.dr, w.frame) else w.wet) in water_step(wd, l2, w.frame, g2.x / 1000, (g2.y - 1) / 1000)) end) else w.wet) in
  if hearts <= 0 then (mmgems = mmg, squirrels = sqs, limbgraph = w.limbgraph, carpet = (on = false, vx = 0, vy = 0, face = 1), land = l2, g = start_gnome(l2), rocks = rs, found = w.found + (if gem > 0 then 1 else 0), total = w.total, hearts = 5, hurt = now, trees = w.trees, boughs = w.boughs, houses = w.houses, folk = fs, birds = bs, perches = w.perches, seed = s3, frame = w.frame + 1, wet = ws1)
  else (mmgems = mmg, squirrels = sqs, limbgraph = w.limbgraph, carpet = carpet, land = l2, g = g2, rocks = rs, found = w.found + (if gem > 0 then 1 else 0), total = w.total, hearts = hearts, hurt = (if hurt_now then now else w.hurt), trees = w.trees, boughs = w.boughs, houses = w.houses, folk = fs, birds = bs, perches = w.perches, seed = s3, frame = w.frame + 1, wet = ws1);
# the water made, from the plan, the first time Q turns it on #
let with_water : Game -> Game = fun w ->
  case w.wet.wat
  | [] => (mmgems = w.mmgems, squirrels = w.squirrels, limbgraph = w.limbgraph, carpet = w.carpet, land = w.land, g = w.g, rocks = w.rocks, found = w.found, total = w.total, hearts = w.hearts, hurt = w.hurt, trees = w.trees, boughs = w.boughs, houses = w.houses, folk = w.folk, birds = w.birds, perches = w.perches, seed = w.seed, frame = w.frame, wet = make_water(w))
  | _ => w
  end;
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
# a fixture in its tile: a ladder (two rails, three rungs), a platform (a plank across the tile's top), a stair (two steps), a rope bridge (planks under two ropes) #
let wood : Float = 9071402.;
let fix_ops : ([Float], Int, Float, Float) -> [Float] = fun (buf, f, x, y) ->
  if f == 1 then
    (let b = rect(fill(buf, 0., wood), 0., x +. u *. 0.22, y, u *. 0.1, u +. 0.5) in
     let b = rect(b, 0., x +. u *. 0.68, y, u *. 0.1, u +. 0.5) in
     let b = rect(b, 0., x +. u *. 0.22, y +. u *. 0.15, u *. 0.56, u *. 0.08) in
     let b = rect(b, 0., x +. u *. 0.22, y +. u *. 0.48, u *. 0.56, u *. 0.08) in
     rect(b, 0., x +. u *. 0.22, y +. u *. 0.81, u *. 0.56, u *. 0.08))
  else if f == 2 then rect(fill(rect(fill(buf, 0., wood), 0., x, y, u +. 0.5, u *. 0.2), 0., 6045726.), 0., x, y +. u *. 0.17, u +. 0.5, u *. 0.06)
  else if f == 3 then rect(rect(fill(buf, 0., wood), 0., x, y +. u *. 0.45, u +. 0.5, u *. 0.12), 0., x, y +. u *. 0.92, u +. 0.5, u *. 0.08)
  else if f == 4 then
    (let b = rect(fill(buf, 0., 10910808.), 0., x, y +. u *. 0.02, u +. 0.5, u *. 0.14) in
     rect(fill(b, 0., 13219456.), 0., x, y -. u *. 0.45, u +. 0.5, u *. 0.04))
  else buf;
# a gem: a diamond in its colour (the page's GEMS), a white glint #
let gem_colour : Int -> Float = fun k -> if k == 1 then 15680580. else if k == 2 then 2278750. else if k == 3 then 3900150. else if k == 4 then 11032055. else 16096779.;
let gem_ops : ([Float], Int, Float, Float) -> [Float] = fun (buf, k, x, y) ->
  let z = u *. 0.3 in
  let b = fill(buf, 0., gem_colour(k)) in
  let b = mv(b, 0., x, y -. z) in let b = ln(b, 0., x +. z *. 0.85, y) in let b = ln(b, 0., x, y +. z) in let b = ln(b, 0., x -. z *. 0.85, y) in
  let b = w1(w1(b, 0., 9.), 0., 10.) in
  rect(fill(b, 0., 16777215.), 0., x -. z *. 0.3, y -. z *. 0.5, z *. 0.3, z *. 0.3);
# a column's tiles from row r0 to r1, drawn: open tiles show the sky (or, under the land, the dug earth's back wall) #
let col_ops : ([Float], [Int], Int, Int, Int, Int) -> [Float] = fun (buf, ts, r, r1, c, s) ->
  case ts
  | [] => buf
  | t :: rest =>
    if r > r1 then buf else
    let x = float_of_int(c) *. u in
    let y = float_of_int(r) *. u in
    let b = (if md(t, 16) == 0 || fix_of(t) > 0 then fix_ops((if r > s && fix_of(t) == 0 then rect(fill(buf, 0., 4007199.), 0., x, y, u +. 0.5, u +. 0.5) else buf), fix_of(t), x, y)
      else (let b1 = rect(fill(buf, 0., colour_of(t)), 0., x, y, u +. 0.5, u +. 0.5) in
        let b2 = (if r == s && md(t, 16) == 1 then rect(fill(b1, 0., 5149753.), 0., x, y, u +. 0.5, u *. 0.22) else b1) in
        if gem_of(t) > 0 then gem_ops(b2, gem_of(t), x +. u *. 0.5, y +. u *. 0.5) else b2)) in
    col_ops(b, rest, r + 1, r1, c, s)
  end;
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
# the trees, behind the ground's fixtures: a trunk (a great tree's as wide as its ladder or stair and more), a crown; only those near the window #
let trunk_ops : ([Float], [Trunk], Float, Float) -> [Float] = fun (buf, ts, x0, x1) ->
  case ts
  | [] => buf
  | t :: rest =>
    let cx = (float_of_int(t.x) +. 0.5) *. u in
    if cx <. x0 -. u *. 12. || cx >. x1 +. u *. 12. then trunk_ops(buf, rest, x0, x1) else
    let wd = (if t.great then (float_of_int(t.half) *. 2. +. 1.6) *. u else u *. 0.55) in
    let top = float_of_int(t.foot - t.h) *. u in
    let foot = float_of_int(t.foot) *. u in
    let b = rect(fill(buf, 0., 7027247.), 0., cx -. wd *. 0.5, top +. u, wd, foot -. top -. u) in
    let cr = (if t.great then u *. 7. else u *. (1.2 +. float_of_int(t.h) *. 0.18)) in
    let b = el(b, 0., cx, top +. cr *. 0.4, cr, cr *. 0.75, 3051597., 0.) in
    trunk_ops(el(b, 0., cx -. cr *. 0.3, top +. cr *. 0.2, cr *. 0.55, cr *. 0.4, 4569658., 0.), rest, x0, x1)
  end;
# a great tree's limbs: a bough under each platform, from the trunk out #
let bough_ops : ([Float], [Bough], Float, Float) -> [Float] = fun (buf, bs, x0, x1) ->
  case bs
  | [] => buf
  | b :: rest =>
    let cx = (float_of_int(b.x) +. 0.5) *. u in
    if cx <. x0 -. u *. 30. || cx >. x1 +. u *. 30. then bough_ops(buf, rest, x0, x1) else
    let len = float_of_int(b.half + b.len) *. u +. u *. 0.5 in
    let lx = (if b.side > 0 then cx else cx -. len) in
    bough_ops(rect(fill(buf, 0., 6045726.), 0., lx, float_of_int(b.row) *. u +. u *. 0.18, len, u *. 0.32), rest, x0, x1)
  end;
# a tree house on its platform, in its style's colours (the rules' styles): walls, a roof, a door and a window; a bird's or squirrel's house, small, on a post #
let style_at : ([Style], Int) -> Style = fun (ss, i) -> case ss | [] => (name = "", latin = "", roof = 0, walls = 13421772, roofc = 6697728, trim = 16777215, clad = 0, win = 0, more = 0) | x :: rest => if i <= 0 then x else style_at(rest, i - 1) end;
let house_ops : ([Float], [House], Float, Float) -> [Float] = fun (buf, hs, x0, x1) ->
  case hs
  | [] => buf
  | h :: rest =>
    let cx = (h.x +. 0.5) *. u in
    if cx <. x0 -. u *. 6. || cx >. x1 +. u *. 6. then house_ops(buf, rest, x0, x1) else
    let base = float_of_int(h.row) *. u in
    if h.small then
      (let b = rect(fill(buf, 0., 9071402.), 0., cx -. u *. 0.06, base -. u *. 0.6, u *. 0.12, u *. 0.6) in
       let b = rect(fill(b, 0., (if h.style == 100 then 12884041. else 10053171.)), 0., cx -. u *. 0.3, base -. u *. 1.15, u *. 0.6, u *. 0.55) in
       let b = el(b, 0., cx, base -. u *. 0.88, u *. 0.1, u *. 0.1, 2236962., 0.) in
       house_ops(b, rest, x0, x1))
    else
      (let st = style_at(styles, md(h.style, 16)) in
       let wd = u *. 3. in let ht = u *. 2.2 in
       let lx = cx -. wd *. 0.5 in let ty = base -. ht in
       let b = rect(fill(buf, 0., float_of_int(st.walls)), 0., lx, ty, wd, ht) in
       let b = fill(b, 0., float_of_int(st.roofc)) in
       let b = mv(b, 0., lx -. u *. 0.3, ty) in let b = ln(b, 0., cx, ty -. u *. 1.3) in let b = ln(b, 0., lx +. wd +. u *. 0.3, ty) in
       let b = w1(w1(b, 0., 9.), 0., 10.) in
       let b = rect(fill(b, 0., float_of_int(st.trim)), 0., cx -. u *. 0.32, base -. u *. 1.15, u *. 0.64, u *. 1.15) in
       let b = rect(fill(b, 0., 4864311.), 0., cx -. u *. 0.24, base -. u *. 1.07, u *. 0.48, u *. 1.07) in
       let b = rect(fill(b, 0., 16772787.), 0., lx +. u *. 0.3, ty +. u *. 0.45, u *. 0.6, u *. 0.5) in
       house_ops(b, rest, x0, x1))
  end;
# the villagers, Gnome world's gnome in their own colours: a cap, a coat and a beard by their number #
let caps : [Float] = [13382451., 2263842., 3368601., 10040217., 14251782., 6697830.];
let coats : [Float] = [3368601., 7829367., 10053222., 3355494., 6710835., 2272841.];
let nth_f : ([Float], Int) -> Float = fun (xs, i) -> case xs | [] => 0. | x :: rest => if i <= 0 then x else nth_f(rest, i - 1) end;
let folk_look : Int -> Look = fun k ->
  (size = 0.92, cap = nth_f(caps, md(k, 6)), capDk = 6697728., brim = 6697728., coat = nth_f(coats, md(k * 5 + 1, 6)), coatDk = 2236962., cuff = 15658734., legFar = 3355443.,
   hair = 15658734., hair2 = 13421772., hairDk = 10066329., brow = 10066329., nose = 2.6, beard = md(k, 3) != 1, dress = md(k, 3) == 1, apron = 0., braids = md(k, 3) == 1,
   pigtails = false, ponytail = false, fringe = false, lashes = md(k, 3) == 1, freckles = md(k, 4) == 2, striped = md(k, 5) == 0, stripe = 15658734.);
let folk_ops : ([Float], [Folk], Float, Float, Float) -> [Float] = fun (buf, fs, x0, x1, now) ->
  case fs
  | [] => buf
  | f :: rest =>
    let x = f.v.x *. u in
    if x <. x0 -. u *. 3. || x >. x1 +. u *. 3. then folk_ops(buf, rest, x0, x1, now) else
    let walking = f.v.mode ==. 1. in
    let args = (x = x, y = f.v.y *. u -. 0.48 *. u, u = u *. 0.9, d = (if walking then (if f.v.face >. 0. then 1 else 3) else 2),
      ready = true, moving = walking, now = now +. float_of_int(f.look) *. 377., diving = false, loves = false, lamp = false, cheer = false, swim = false,
      stroke = false, poseT = 0., hasPose = false, tail = false, wag = 0., shod = false, finned = false, pi = 3.14159) in
    folk_ops(gnome(args, folk_look(f.look), buf, 0.), rest, x0, x1, now)
  end;
# a songbird: a body and a head (a jay blue, a robin brown with a red breast), wings up and down as it flies #
let birds_ops : ([Float], [Bird], Float, Float, Float) -> [Float] = fun (buf, bs, x0, x1, now) ->
  case bs
  | [] => buf
  | b :: rest =>
    let x = b.x *. u in
    let y = b.y *. u -. u *. 0.16 in
    if x <. x0 -. u || x >. x1 +. u then birds_ops(buf, rest, x0, x1, now) else
    let body = (if b.jay then 4881355. else 9139029.) in
    let fx = float_of_int(b.face) in
    let bb = el(buf, 0., x, y, u *. 0.2, u *. 0.13, body, 0.) in
    let bb = el(bb, 0., x +. fx *. u *. 0.17, y -. u *. 0.1, u *. 0.09, u *. 0.09, body, 0.) in
    let bb = (if b.jay then bb else el(bb, 0., x +. fx *. u *. 0.08, y +. u *. 0.02, u *. 0.08, u *. 0.07, 14104139., 0.)) in
    let bb = rect(fill(bb, 0., 16764006.), 0., x +. fx *. u *. 0.24 -. u *. 0.03, y -. u *. 0.11, u *. 0.07, u *. 0.03) in
    let bb = (if b.mode == 2 then el(bb, 0., x -. fx *. u *. 0.02, y -. u *. 0.1 +. sin(now /. 50.) *. u *. 0.08, u *. 0.16, u *. 0.06, body, 0.) else bb) in
    birds_ops(bb, rest, x0, x1, now)
  end;
# a squirrel: a reddish body and a big curled tail, where it is between its two points #
let chunk_at : ([[(x = Float, y = Float)]], Int) -> [(x = Float, y = Float)] = fun (xs, j) -> case xs | [] => [] | x :: rest => if j <= 0 then x else chunk_at(rest, j - 1) end;
let point_at : ([(x = Float, y = Float)], Int) -> (x = Float, y = Float) = fun (xs, j) -> case xs | [] => (x = 0., y = 0.) | x :: rest => if j <= 0 then x else point_at(rest, j - 1) end;
let pt_of : (Limbs, Float) -> (x = Float, y = Float) = fun (lg, i) ->
  let k = int_of_float(i) in point_at(chunk_at(lg.pts, k / 32), md(k, 32));
let squirrels_ops : ([Float], [Squirrel], Limbs, Float, Float) -> [Float] = fun (buf, qs, lg, x0, x1) ->
  case qs
  | [] => buf
  | q :: rest =>
    let a = pt_of(lg, q.at) in let b = pt_of(lg, q.to) in
    let x = (a.x +. (b.x -. a.x) *. q.f) *. u in
    let y = (a.y +. (b.y -. a.y) *. q.f) *. u -. u *. 0.18 in
    if x <. x0 -. u || x >. x1 +. u then squirrels_ops(buf, rest, lg, x0, x1) else
    let fx = (if b.x <. a.x then 0. -. 1. else 1.) in
    let bb = el(buf, 0., x -. fx *. u *. 0.2, y -. u *. 0.12, u *. 0.15, u *. 0.24, 11032612., 0.) in
    let bb = el(bb, 0., x, y, u *. 0.18, u *. 0.11, 10506797., 0.) in
    let bb = el(bb, 0., x +. fx *. u *. 0.16, y -. u *. 0.06, u *. 0.08, u *. 0.08, 10506797., 0.) in
    let bb = (if q.acorn then el(bb, 0., x +. fx *. u *. 0.24, y, u *. 0.05, u *. 0.06, 9071402., 0.) else bb) in
    squirrels_ops(bb, rest, lg, x0, x1)
  end;
# the magic carpet under the gnome's feet: a red rug with a gold border and tassels, rippling #
let carpet_ops : ([Float], Gnome, Float) -> [Float] = fun (buf, g, now) ->
  let x = float_of_int(g.x) /. 1000. *. u in
  let y = float_of_int(g.y) /. 1000. *. u in
  let wd = u *. 1.7 in
  let wave : Float -> Float = fun k -> sin(now /. 120. +. k) *. u *. 0.06 in
  let b = fill(buf, 0., 12597547.) in
  let b = mv(b, 0., x -. wd *. 0.5, y +. wave(0.)) in
  let b = ln(b, 0., x, y +. wave(1.5)) in let b = ln(b, 0., x +. wd *. 0.5, y +. wave(3.)) in
  let b = ln(b, 0., x +. wd *. 0.5, y +. u *. 0.16 +. wave(3.)) in let b = ln(b, 0., x, y +. u *. 0.16 +. wave(1.5)) in
  let b = ln(b, 0., x -. wd *. 0.5, y +. u *. 0.16 +. wave(0.)) in
  let b = w1(w1(b, 0., 9.), 0., 10.) in
  let b = rect(fill(b, 0., 16766720.), 0., x -. wd *. 0.42, y +. u *. 0.06 +. wave(1.5), wd *. 0.84, u *. 0.04) in
  let b = rect(b, 0., x -. wd *. 0.56, y +. u *. 0.03 +. wave(0.), u *. 0.07, u *. 0.1) in
  rect(b, 0., x +. wd *. 0.49, y +. u *. 0.03 +. wave(3.), u *. 0.07, u *. 0.1);
# (water) a colour part of the way (f, 0 to 1) from a to b #
let mixc : (Int, Int, Float) -> Float = fun (a, b, f) ->
  let ch : Int -> Int = fun k -> (let x = md(a / k, 256) in let y = md(b / k, 256) in int_of_float(floor(float_of_int(x) +. float_of_int(y - x) *. f))) in
  float_of_int(ch(65536) * 65536 + ch(256) * 256 + ch(1));
# a column's tiles drawn with the water: an open tile's water standing in it as high as its share, lighter blue to deeper; ground with pores darker blue the wetter it is (half the way to blue when full) #
let col_ops_w : ([Float], [Int], [Float], Int, Int, Int, Int) -> [Float] = fun (buf, ts, wts, r, r1, c, s) ->
  case ts
  | [] => buf
  | t :: rest =>
    if r > r1 then buf else
    let wv = (case wts | [] => 0. | x :: _ => x end) in
    let wmore = (case wts | [] => [] | _ :: wr => wr end) in
    let x = float_of_int(c) *. u in
    let y = float_of_int(r) *. u in
    let b = (if md(t, 16) == 0 || fix_of(t) > 0 then
        (let b0 = fix_ops((if r > s && fix_of(t) == 0 then rect(fill(buf, 0., 4007199.), 0., x, y, u +. 0.5, u +. 0.5) else buf), fix_of(t), x, y) in
         if wv >. 0.02 then rect(fill(b0, 0., mixc(8369151, 2777776, wv)), 0., x, y +. u *. (1. -. wv), u +. 0.5, u *. wv +. 0.5) else b0)
      else (let k = md(t, 16) in
        let cl = (if wnth(wpores, wmat(t)) >. 0. then mixc(nth_i(colours, k), 2772879, wv *. 0.5) else colour_of(t)) in
        let b1 = rect(fill(buf, 0., cl), 0., x, y, u +. 0.5, u +. 0.5) in
        let b2 = (if r == s && k == 1 then rect(fill(b1, 0., 5149753.), 0., x, y, u +. 0.5, u *. 0.22) else b1) in
        if gem_of(t) > 0 then gem_ops(b2, gem_of(t), x +. u *. 0.5, y +. u *. 0.5) else b2)) in
    col_ops_w(b, rest, wmore, r + 1, r1, c, s)
  end;
let cols_ops_w : ([Float], [[Int]], [[Float]], [Int], Int, Int, Int, Int) -> [Float] = fun (buf, cs, wcs, tops, c, c1, r0, r1) ->
  if c > c1 then buf else
  (case cs
   | [] => buf
   | col :: rest =>
     let s = (case tops | [] => 0 | t :: _ => t end) in
     let more = (case tops | [] => [] | _ :: tr => tr end) in
     let wcol = (case wcs | [] => [] | wc :: _ => wc end) in
     let wrest = (case wcs | [] => [] | _ :: wr => wr end) in
     cols_ops_w(col_ops_w(buf, wdrop_i(col, r0), drop_f(wcol, r0), r0, r1, c, s), rest, wrest, more, c + 1, c1, r0, r1)
   end);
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
   ready = true, moving = moving, now = now, diving = false, loves = false, lamp = true, cheer = false, swim = g.swim,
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
  let b = trunk_ops(b, w.trees, m.camx, m.camx +. vw) in
  let b = bough_ops(b, w.boughs, m.camx, m.camx +. vw) in
  let b = (if m.water && (case w.wet.wat | [] => false | _ => true end) then cols_ops_w(b, drop_c(l.cols, c0), drop_fc(w.wet.wat, c0), drop_i(l.top, c0), c0, c1, r0, r1i)
    else cols_ops(b, drop_c(l.cols, c0), drop_i(l.top, c0), c0, c1, r0, r1i)) in
  let b = house_ops(b, w.houses, m.camx, m.camx +. vw) in
  let b = rocks_ops(b, w.rocks, m.clock) in
  let b = folk_ops(b, w.folk, m.camx, m.camx +. vw, m.clock) in
  let b = birds_ops(b, w.birds, m.camx, m.camx +. vw, m.clock) in
  let b = squirrels_ops(b, w.squirrels, w.limbgraph, m.camx, m.camx +. vw) in
  let b = (if w.carpet.on then carpet_ops(b, g, m.clock) else b) in
  let b = gnome(gnome_args(g, m.clock, m.moving), look, b, 0.) in
  w1(b, 0., 16.);
# ---- the minimap (the page's, top right): the whole world 224 by 52, a pixel four tiles; the land's outline, the gems still in the ground, the window the view shows, the gnome #
let mw : Float = 224.;
let mh : Float = 52.;
let mm_land : ([Float], [Int], Int) -> [Float] = fun (buf, tops, c) ->
  case tops
  | [] => buf
  | t :: rest =>
    if md(c, 4) != 0 then mm_land(buf, rest, c + 1) else
    mm_land(ln(buf, 0., float_of_int(c) /. 4., float_of_int(t) /. 4.), rest, c + 1)
  end;
# a list of drawing put on the buffer in its order (both newest first) #
let app_f : ([Float], [Float]) -> [Float] = fun (xs, acc) -> case xs | [] => acc | x :: rest => x :: app_f(rest, acc) end;
let rev_onto_f : ([Float], [Float]) -> [Float] = fun (xs, acc) -> case xs | [] => acc | _ => app_f(xs, acc) end;
let minimap_ops : (Game, Model) -> [Float] = fun (w, m) ->
  let b = rect(fill([], 0., 9418751.), 0., 0., 0., mw, mh) in
  let b = fill(b, 0., 7029815.) in
  let b = mv(b, 0., 0., mh) in
  let b = mm_land(b, w.land.top, 0) in
  let b = ln(ln(b, 0., mw, mh), 0., 0., mh) in
  let b = w1(w1(b, 0., 9.), 0., 10.) in
  let b = rev_onto_f(w.mmgems, fill(b, 0., 16766720.)) in
  let b = w1(line(b, 0., 16777215., 1.), 0., 6.) in
  let b = w5(b, 0., 47., m.camx /. u /. 4., m.camy /. u /. 4., vw /. u /. 4., vh /. u /. 4.) in
  let b = w1(b, 0., 11.) in
  rect(fill(b, 0., 15680580.), 0., float_of_int(w.g.x) /. 4000. -. 1.5, float_of_int(w.g.y) /. 4000. -. 3., 3., 3.);
let layer = fun ops : [Float] ->
  Html.node("hazel-canvas", [Attr.create("width", "952"), Attr.create("height", "560"), Attr.style([("display", "block")]), Attr.ops_rev(ops)], []);
# ---- the clock: a world step for each 1/60 s of the wall clock, at most 4 a frame #
let with_play : (Model, Play) -> Model = fun (m, p) -> (play = p, keys = m.keys, camx = m.camx, camy = m.camy, clock = m.clock, last = m.last, moving = m.moving, water = m.water, wcheck = m.wcheck);
let with_keys : (Model, Keys) -> Model = fun (m, k) -> (play = m.play, keys = k, camx = m.camx, camy = m.camy, clock = m.clock, last = m.last, moving = m.moving, water = m.water, wcheck = m.wcheck);
# (water2) C: the check's answer, for the HUD #
let with_check : (Model, String) -> Model = fun (m, c) -> (play = m.play, keys = m.keys, camx = m.camx, camy = m.camy, clock = m.clock, last = m.last, moving = m.moving, water = m.water, wcheck = c);
# Q: the water on or off #
let with_water_on : (Model, Bool) -> Model = fun (m, on) -> (play = m.play, keys = m.keys, camx = m.camx, camy = m.camy, clock = m.clock, last = m.last, moving = m.moving, water = on, wcheck = m.wcheck);
let tick1 : (Model, Float) -> Model = fun (m, now) ->
  case m.play
  | Waiting => (let w = new_game(7) in
      (play = Playing(w), keys = m.keys, camx = cam_goal_x(w.g), camy = cam_goal_y(w.g), clock = now, last = m.last, moving = false, water = m.water, wcheck = m.wcheck))
  | Playing(w0) =>
    let w = (if m.water then with_water(w0) else w0) in
    let w2 = world_step(w, m.keys, now, m.water) in
    let g2 = w2.g in
    let k = m.keys in
    let k2 = (left = k.left, right = k.right, up = k.up, down = k.down, dig = k.dig, dash = k.dash, jump = false, ride = false) in
    (play = Playing(w2), keys = k2,
     camx = m.camx +. (cam_goal_x(g2) -. m.camx) *. 0.12, camy = m.camy +. (cam_goal_y(g2) -. m.camy) *. 0.12,
     clock = now, last = m.last, moving = g2.vx > 10 || g2.vx < 0 - 10, water = m.water, wcheck = m.wcheck)
  end;
let step_ms = 1000. /. 60.;
let with_last : (Model, Float) -> Model = fun (m, t) -> (play = m.play, keys = m.keys, camx = m.camx, camy = m.camy, clock = m.clock, last = t, moving = m.moving, water = m.water, wcheck = m.wcheck);
let run_ticks : (Model, Float, Float) -> Model = fun (m, now, n) -> if n <=. 0. then m else run_ticks(tick1(m, now), now, n -. 1.);
let ticks : (Model, Float) -> Model = fun (m, now) ->
  let gap = now -. m.last in
  if m.last <=. 0. || gap >. 250. || gap <. 0. then with_last(tick1(m, now), now) else
  let n = floor(gap /. step_ms) in
  if n <. 1. then m else with_last(run_ticks(m, now, (if n >. 4. then 4. else n)), m.last +. n *. step_ms);
# the keys, as the game has them: arrows or WASD, Z up too, X dig, Shift dash #
let key_set : (Keys, String, Bool) -> Keys = fun (k, key, on) ->
  let l = (if key == "ArrowLeft" || key == "a" then on else k.left) in
  let r = (if key == "ArrowRight" || key == "d" then on else k.right) in
  let isup = key == "ArrowUp" || key == "w" || key == "z" in
  let up = (if isup then on else k.up) in
  let dn = (if key == "ArrowDown" || key == "s" then on else k.down) in
  let dg = (if key == "x" then on else k.dig) in
  let ds = (if key == "Shift" then on else k.dash) in
  # R (or E): the carpet out or rolled up, once a press #
  let rd = k.ride || (on && (key == "r" || key == "e")) in
  (left = l, right = r, up = up, down = dn, dig = dg, dash = ds, jump = k.jump || (isup && on && !k.up), ride = rd);
let subs = fun _m : Model -> Sub.animation_frame_clock(fun t -> Tick(t));
let update = fun m : Model -> fun a : Action ->
  case a
  | Tick(now) => Pure(ticks(m, now))
  | KeyDown(k) => Pure(if k == "q" then with_water_on(m, !m.water)
      else if k == "c" then (case m.play
        | Playing(w) => (case w.wet.wat | [] => m | _ =>
            (let o = water_check(w.wet, w.wet, w.land, w.frame, w.g.x / 1000, (w.g.y - 1) / 1000, 20, 0, 0) in
             with_check(m, "   check: " ++ string_of_int(o.steps) ++ " steps, " ++ string_of_int(o.tiles) ++ " tiles, " ++ (if o.bad == 0 then "same" else string_of_int(o.bad) ++ " DIFFER")))
          end)
        | _ => m end)
      else with_keys(m, key_set(m.keys, k, true)))
  | KeyUp(k) => Pure(with_keys(m, key_set(m.keys, k, false)))
  end;
let hearts_text : Int -> String = fun n -> if n <= 0 then "" else "❤️" ++ hearts_text(n - 1);
let view = fun m : Model -> Pure(
  Html.div([Attr.create("tabindex", "0"), Attr.title("click, then: arrows (or WASD) to run, climb and jump, X to dig, Shift to dash, R for the magic carpet, Q the water"),
            Attr.style([("font-family", "system-ui, sans-serif"), ("outline", "none")]),
            Attr.on_key_down(fun (e : Attr.KeyEvent) -> KeyDown(e.key)),
            Attr.on_key_up(fun (e : Attr.KeyEvent) -> KeyUp(e.key))], [
    (case m.play
     | Waiting => Html.div([Attr.style([("width", "952px"), ("height", "560px"), ("background", "#8fb7ff")])], [Html.text("Gnome World: making level 1")])
     | Playing(w) => Html.div([Attr.style([("position", "relative"), ("width", "952px"), ("height", "560px")])], [layer(world_ops(w, m)),
         Html.div([Attr.style([("position", "absolute"), ("left", "10px"), ("top", "8px"), ("padding", "4px 10px"), ("border-radius", "8px"), ("background", "rgba(255,255,255,0.78)"), ("font-size", "16px"), ("font-weight", "600")])],
           [Html.text("💎 " ++ string_of_int(w.found) ++ " / " ++ string_of_int(w.total) ++ "   " ++ hearts_text(w.hearts) ++ (if w.carpet.on then "   🧞" else "") ++ (if m.water then "   💧 " ++ string_of_int(w.wet.awake) ++ " blocks, " ++ string_of_int(w.wet.tiles) ++ " tiles" ++ m.wcheck else ""))]),
         Html.div([Attr.style([("position", "absolute"), ("right", "10px"), ("top", "8px"), ("border", "2px solid rgba(255,255,255,0.85)"), ("border-radius", "4px"), ("line-height", "0")])],
           [Html.node("hazel-canvas", [Attr.create("width", "224"), Attr.create("height", "52"), Attr.style([("display", "block")]), Attr.ops_rev(minimap_ops(w, m))], [])])])
     end)
  ]));
let expand = Functional(fun m : Model -> case m.play | Waiting => (x = 0., y = 0., gems = 0., hearts = 5.) | Playing(w) => (x = float_of_int(w.g.x) /. 1000., y = float_of_int(w.g.y) /. 1000., gems = float_of_int(w.found), hearts = float_of_int(w.hearts)) end);
let shape = Block(140, 36)
'''

# (^ticket(1018)) a livelit's member sees only the members above it, and a use of one defined below is a type error that
# leaves the slide on its first view (twice on 12-12: gem_ops, app_f): refuse to write such a slide
import re as _re
_defs = {}
_lines = GLUE.split("\n")
for _i, _l in enumerate(_lines):
    _m = _re.match(r"let (\w+)\b", _l)
    if _m and _m.group(1) not in _defs: _defs[_m.group(1)] = _i
_bad = []
for _i, _l in enumerate(_lines):
    _code = _re.sub(r"#[^#]*#?", "", _l)
    for _w in _re.findall(r"\b([a-z_][A-Za-z0-9_]*)\s*\(", _code):
        if _w in _defs and _defs[_w] > _i and not _re.match(r"\s+let " + _w + r"\b", _l):
            # (a local let of the same name, deeper, is not the member)
            _local = any(_re.match(r"\s+let " + _w + r"\b", _lines[_j]) for _j in range(max(0, _i - 40), _i + 1))
            if not _local: _bad.append(f"{_w} (used on glue line {_i + 1}, defined on {_defs[_w] + 1})")
if _bad: sys.exit("make_world.py: used before it is defined: " + ", ".join(sorted(set(_bad))))
head = ("# Gnome World (^ticket(1018)): Gnome world's rules as a livelit, its model #\n"
        "# foreign. Level 1's land from the world's plan, the gnome's step by the #\n"
        "# rules, digging, gems and falling boulders, a camera that scrolls after it #\n"
        "# Click the world, then: arrows or WASD, X to dig, Shift to dash, R the carpet #\n")
# (^ticket(1074)) the use's model is the ref init answered: the same id as the foreign(key, snapshot) use had, and the first state
use = ("# The game. Its model is the ref init answered: the id foreign_new #\n"
       "# allocated, and the state as of then. The editor keeps the live state #\n"
       "# beside the program, under that id; this text does not change in play. #\n"
       "# To the program the use is a query, and a field read of it reads #\n"
       "let world = ^^livelit(^world(ForeignRef(\"b1e4a7c2-9d3f-4e18-a6b5-2c7f0e1d1018\", "
       "(play = Waiting, keys = (left = false, right = false, up = false, down = false, dig = false, dash = false, jump = false, ride = false), camx = 0., camy = 0., clock = 0., last = 0., moving = false, water = false, wcheck = \"\")))) in\nworld.gems\n")
outer_types = ("# The world's tiles kept in columns, each column its 208 tiles top down, so a dig makes one column again; and each column's surface row #\n"
  "type Land = (cols = [[Int]], top = [Int]) in\n"
  "# The keys held, and whether up was pressed since the last step (a jump) #\n"
  "type Keys = (left = Bool, right = Bool, up = Bool, down = Bool, dig = Bool, dash = Bool, jump = Bool, ride = Bool) in\n"
  "# A boulder, as the rules step it (Boulder.hz): its tile, how far it has fallen into the next, its wobble, whether it falls #\n"
  "type Rock = (c = Int, r = Int, oy = Float, wob = Int, falling = Bool) in\n"
  "# The game: the land, the gnome, the boulders, the gems found and how many there are, the hearts and when the gnome was last hurt #\n"
  "# A tree house (style 0 to 15, the rules' styles; or small, a bird's or a squirrel's), where it hangs: x across in tiles, the row of its limb's platform, the side it hangs to #\n"
  "type House = (style = Int, x = Float, row = Int, side = Int, small = Bool) in\n"
  "# A tree, to draw: its column, the row of its foot, its height in tiles, its trunk's half width (great trees), and whether it is a great tree #\n"
  "type Trunk = (x = Int, foot = Int, h = Int, half = Int, great = Bool) in\n"
  "# A great tree's limb, to draw: the tree's column, the platform's row, its side and length #\n"
  "type Bough = (x = Int, row = Int, side = Int, len = Int, half = Int) in\n"
  "# Another gnome, a villager of a tree house, as the rules walk it (Folk.walk): where it is (tiles), its mind, the span of its platform (a to b), and its look's number #\n"
  "type Folk = (v = (x = Float, y = Float, face = Float, mode = Float, timer = Float, to = Float, step = Float, busy = Bool, fresh = Bool), a = Float, b = Float, look = Int) in\n"
  "# A songbird, as the rules step it (Bird.step) #\n"
  "type Bird = (jay = Bool, x = Float, y = Float, mode = Int, face = Int, wait = Int, peck = Int, home = Float, hashome = Bool, perch = Int, hop = (on = Bool, x0 = Float, x1 = Float, t = Float), fly = (x0 = Float, y0 = Float, x1 = Float, y1 = Float, t = Float, dur = Float, next = Int)) in\n"
  "# A perch: its number, where it is (tiles) #\n"
  "type Perch = (i = Int, x = Float, y = Float) in\n"
  "# The magic carpet (N's, the gnome has it from the start): whether it is out, its speed across and up or down, the way it faces #\n"
  "type Carpet = (on = Bool, vx = Int, vy = Int, face = Int) in\n"
  "# A squirrel, as the rules step it (Folk.squirrel): the point it is at and the one it runs to (in the trees' graph), the one before, how far along, its wait, whether it sits, holds an acorn, is scared or scolds #\n"
  "type Squirrel = (at = Float, to = Float, prev = Float, f = Float, wait = Float, sat = Bool, acorn = Bool, scared = Bool, scold = Bool) in\n"
  "# The great trees' graph for the squirrels: its points (tiles), and each one's neighbours, both in chunks of 32, as the rules take them #\n"
  "type Limbs = (pts = [[(x = Float, y = Float)]], nbs = [[[Float]]]) in\n"
  "# An edge of the squirrels' graph, between two of its points #\n"
  "type Edge = (a = Int, b = Int) in\n"
  "# The water (rules/Water.hz, pure), made from the plan when Q first turns it on: each column's water top down (a share of a tile, as the page's 32-bit floats), the roots under the trees (0 to 3), each block of eight tiles square's wake (awake through that frame; 112 block columns of 26), the highest row that can hold water, the way the pass across goes, and the last step's blocks awake near the gnome and tiles handed to the passes #\n"
  "type WaterSt = (wat = [[Float]], roots = [[Int]], wake = [[Int]], from = Int, sweep = Int, awake = Int, tiles = Int) in\n"
  "# What Water.down and Water.across take and give, a tile at a time #\n"
  "type DIn = (wa = Float, wb = Float, pa = Float, pb = Float, fa = Float, fb = Float, cl = Float, root = Int) in\n"
  "type DOut = (wa = Float, wb = Float, moved = Bool) in\n"
  "type ACell = (w = Float, air = Bool, p = Float, f = Float, root = Int, gives = Bool, held = Bool) in\n"
  "type AOut = (w = Float, moved = Bool) in\n"
  "# A row of the strip of columns the passes step: its row, each column's water, ground, roots, and whether its block is awake (it gives) #\n"
  "type WRow = (r = Int, w = [Float], m = [Int], rt = [Int], gv = [Bool]) in\n"
  "# A block's moves in a row: any tile, its first column, its last; and the blocks to wake in a block row, a flag for each block column from the one before the window's #\n"
  "type Trip = (own = Bool, lo = Bool, hi = Bool) in\n"
  "type WAcc = (br = Int, f = [Bool]) in\n"
  "type Game = (mmgems = [Float], squirrels = [Squirrel], limbgraph = Limbs, carpet = Carpet, land = Land, g = Gnome, rocks = [Rock], found = Int, total = Int, hearts = Int, hurt = Float, trees = [Trunk], boughs = [Bough], houses = [House], folk = [Folk], birds = [Bird], perches = [Perch], seed = Float, frame = Int, wet = WaterSt) in\n"
  "# A world waiting to be made at its first step, or being played #\n"
  "type Play = + Waiting + Playing(Game) in\n")
# (^ticket(1018); Matthew's Firefox, 12-12: "Exception during Calculate: Stack overflow") the livelit's members nest,
# one inside the next, and every member of the rules' modules went in, used or not (beavers, villages, roots, insects,
# hawks, ducks): only the definitions the slide reaches are kept, found from the glue by the names each one uses
def chunks_of(text):
    """a module's top-level pieces: (names it defines, its text with the comments before it)"""
    out, cur, pending = [], None, []
    for l in text.rstrip().split("\n"):
        if l.startswith("#") or l.strip() == "":
            if cur is not None: out.append(cur); cur = None
            pending.append(l); continue
        m = re.match(r"let \(([^)]*)\)\s*:", l) or re.match(r"let \(([^)]*)\)\s*=", l)
        if m:
            if cur is not None: out.append(cur)
            cur = ([n.strip() for n in m.group(1).split(",")], pending + [l]); pending = []; continue
        m = re.match(r"(?:let|type) (\w+)", l)
        if m:
            if cur is not None: out.append(cur)
            cur = ([m.group(1)], pending + [l]); pending = []; continue
        if cur is None: cur = ([], pending + [l]); pending = []
        else: cur[1].append(l)
    if cur is not None: out.append(cur)
    return out
def words(t): return set(re.findall(r"\b[a-z_][A-Za-z0-9_']*\b", re.sub(r"#[^#]*#?", "", t)))
MODS = [world, boulder, fly, folk, bird, water, gnome]
pieces = [chunks_of(m) for m in MODS]
keep = [[False] * len(ps) for ps in pieces]
need = words(GLUE); changed = True
while changed:
    changed = False
    for mi, ps in enumerate(pieces):
        for pi, (names, lines) in enumerate(ps):
            if not keep[mi][pi] and (not names or any(n in need for n in names)):
                keep[mi][pi] = True; changed = True; need |= words("\n".join(lines))
kept_mods = ["\n".join("\n".join(lines) for (names, lines), k in zip(ps, ks) if k) for ps, ks in zip(pieces, keep)]
world, boulder, fly, folk, bird, water, gnome = [m.rstrip().rstrip(";") for m in kept_mods]
dropped = sum(1 for ks in keep for k in ks if not k)
print(f"pruned {dropped} unreached definitions", file=sys.stderr)
# (^ticket(1018), Firefox's stack) the rules and the gnome's drawing each a module inside the livelit, Rules and Ops: a
# module's members nest inside it, but the module is one member of the livelit's chain, so the deepest the type check
# goes is the chain plus the largest module, not every member of all of them (hazel-jit compiles modules and their dots)
def top_names(t):
    names = set()
    for l in t.split("\n"):
        m = re.match(r"let \(([^)]*)\)\s*[:=]", l)
        if m: names |= {n.strip() for n in m.group(1).split(",")}; continue
        m = re.match(r"let (\w+)", l)
        if m: names.add(m.group(1))
    return names
# (^ticket(1023), the load: 64% of a 230 s load was parsing the slide's text, each piece inserted re-forming the whole
# module around it, remold_mod alone 27%) GNOME_MODULES picks the layout: "split" (default) one module per rules file,
# each small; "two" the Rules and Ops of 6727f32; "none" no modules, every member in the livelit's chain (Firefox's stack
# overflowed on that)
# (12-12, run 49000775340: the CLI's type check of the slide took 402 s with two modules and 778 s with none, against
# gnome-dig's 3.4 s, because Hazel's fast parser rejected the file and the slow one patched it: the rules files' texts,
# each with its trailing ";" stripped, were joined by a newline, so one file's last definition ran into the next file's
# first. Joined by ";" now. "split" also qualified local functions that share a name with another module's: type errors)
LAYOUT = os.environ.get("GNOME_MODULES", "two")
named = [("World", world), ("Boulder", boulder), ("Fly", fly), ("Folk", folk), ("Bird", bird), ("Water", water), ("Ops", gnome)]
if LAYOUT == "two":
    named = [("Rules", ";\n".join(x for _, x in named[:6] if x.strip())), ("Ops", gnome)]
named = [(m, t) for m, t in named if t.strip()]
owner = {}
for m, t in named:
    for n in top_names(t):
        assert n not in owner, ("a name in two modules", n, owner[n], m)
        owner[n] = m
assert not (top_names(GLUE) & set(owner)), ("a glue name also in a module", top_names(GLUE) & set(owner))
def qualify(t, inside=None):
    # (Hazel's comments run from # to the next # or the line's end) only the code between them is qualified
    parts = re.split(r"(#[^#\n]*#?)", t)
    return "".join(p if p.startswith("#") else qualify_code(p, inside) for p in parts)
def qualify_code(t, inside=None):
    # a call of another module's function (name followed by "("), not after a dot; and the one module value read
    # outside its module, styles
    others = {n: m for n, m in owner.items() if m != inside}
    if others:
        t = re.sub(r"(?<![.\w])(" + "|".join(sorted(others, key=len, reverse=True)) + r")(?=\s*\()",
                   lambda mm: others[mm.group(1)] + "." + mm.group(1), t)
    if "styles" in others:
        t = re.sub(r"(?<![.\w])styles\b", others["styles"] + ".styles", t)
    return t
order = [m for m, _ in named]
for i, (m, t) in enumerate(named):
    later = {owner[x] for x in re.findall(r"\b(\w+)\s*\(", re.sub(r"#[^#\n]*#?", "", t)) if owner.get(x) not in (None, m)} - set(order[:i])
    assert not later, ("module", m, "calls into modules below it", later)
# (^ticket(1018), Firefox's "Stack overflow" again, 12-14) the water's glue took the livelit's chain of members from 130
# to 237, each member one let inside the one before it, and Firefox's stack ran out at 6 s (Chrome's did not): the glue's
# plain members go in blocks of GLUE_BLOCK, `let (a, b, ..) = (let a = .. in let b = .. in (a, b, ..));`, each block one
# member of the chain and its members a chain of their own, as hazel-jit's inBlocks does for a module of more than 80
# lets. The livelit's own members (types, init, update, view, ..) and destructuring lets stay as they were
GLUE_BLOCK = int(os.environ.get("GLUE_BLOCK", "16"))
LIVELIT_MEMBERS = {"init", "update", "view", "subs", "expand", "shape"}
def blocked(text, size):
    if size <= 1: return text
    out, run = [], []
    def flush():
        i = 0
        while i < len(run):
            grp = run[i:i + size]; i += size
            if len(grp) == 1:
                out.append("\n".join(grp[0][1])); continue
            names = [n for n, _ in grp]
            inner = []
            for n, lines in grp:
                code = list(lines)
                k = max(j for j, l in enumerate(code) if l.strip() and not l.startswith("#"))
                assert code[k].rstrip().endswith(";"), ("a glue member not ended by ;", n, code[k][-60:])
                code[k] = code[k].rstrip()[:-1] + " in"
                inner.append("\n".join(code))
            tup = "(" + ", ".join(names) + ")"
            out.append("# (a block of the glue's members, one let in the livelit's chain) #\nlet " + tup + " = (\n"
                       + indent("\n".join(inner)) + "\n  " + tup + ");")
        run.clear()
    for names, lines in chunks_of(text):
        first = next((l for l in lines if l.strip() and not l.startswith("#")), "")
        plain = (len(names) == 1 and first.startswith("let " + names[0]) and names[0] not in LIVELIT_MEMBERS
                 and not first.startswith("let ("))
        if plain: run.append((names[0], lines))
        else:
            flush(); out.append("\n".join(lines))
    flush()
    return "\n".join(out)
GLUE = blocked(GLUE, GLUE_BLOCK)
# (12-14) the modules' members too, MODULE_BLOCK at a time: a module is one member of the livelit's chain, but its members
# nest inside it, and Rules (111 members) and Ops were then the deepest chains the type check walked
MODULE_BLOCK = int(os.environ.get("MODULE_BLOCK", "8"))
def blocked_module(t, size):
    t = t.rstrip()
    ended = t.endswith(";")
    b = blocked(t if ended else t + ";", size).rstrip()
    return b if ended else b[:-1]
if LAYOUT != "none":
    named = [(m, blocked_module(qualify(t, m), MODULE_BLOCK)) for m, t in named]
print("glue blocks of", GLUE_BLOCK, ":", sum(1 for l in GLUE.split("\n") if re.match(r"(let|type) ", l)), "members in the livelit's chain", file=sys.stderr)
if LAYOUT == "none":
    body = ";\n".join(indent(t) for _, t in named) + ";\n" + indent(GLUE)
else:
    body = "".join("  module " + m + " = {\n" + indent(indent(t)) + "\n  };\n" for m, t in named) + indent(qualify(GLUE))
# (^ticket(1074)) the state is foreign data behind a ForeignRef that init allocates: Model is the ref, the record is State;
# the step and the drawing are helpers with their types written, each checked against its type as the member was (as
# make_dig.py and make_pinball.py do it)
def rep1(text, a, b):
    assert text.count(a) == 1, (a, text.count(a))
    return text.replace(a, b)
body = re.sub(r"\bModel\b", "State", body)
body = rep1(body, "  type State = (play = Play", "  # The game's state, foreign data; the model is the ref to it #\n  type Model = ForeignRef;\n  type State = (play = Play")
body = rep1(body, "  type Expansion = (x = Float, y = Float, gems = Float, hearts = Float);",
            "  type Expansion = (foreign_ref = ForeignRef, period = Float, project = State -> (x = Float, y = Float, gems = Float, hearts = Float));")
body = rep1(body, "  let init = Pure((play = Waiting", "  let init = foreign_new((play = Waiting")
body = rep1(body, "  let subs = fun _m : State ->", "  let subs = fun _m : Model ->")
_i = body.index("  let update = fun m : State -> fun a : Action ->"); _j = body.index("    end;\n", _i)
_step = body[_i:_j].replace("  let update = fun m : State -> fun a : Action ->", "  let step_state : State -> Action -> State = fun m -> fun a ->")
assert _step.count("Pure(") == 3, _step.count("Pure(")
body = body[:_i] + _step.replace("Pure(", "(") + body[_j:]
body = rep1(body, "  let view = fun m : State -> Pure(",
            "  # update reads the state, steps it and stores it; the model, the ref, #\n  # is as it was #\n"
            "  let update = fun r : Model -> fun a : Action ->\n    do m <- foreign_get(r) in\n"
            "    do _u <- foreign_set(r, step_state(m)(a)) in\n    Pure(r);\n"
            "  let draw_state : State -> (Html.T) = fun m -> (")
body = rep1(body, "  let expand = Functional(fun m : State -> case m.play",
            "  let view = fun r : Model ->\n    do m <- foreign_get(r) in\n    Pure(draw_state(m));\n"
            "  # expand builds the program's query: the ref, how stale an answer #\n  # may be (2 seconds), and a projection from the state #\n"
            "  let expand = Functional(fun r : Model -> (foreign_ref = r, period = 2., project = fun m : State -> case m.play")
body = rep1(body, "hearts = float_of_int(w.hearts)) end);", "hearts = float_of_int(w.hearts)) end));")
out = (head + "\n".join(gtypes) + "\n" + rules_pre + "\n" + outer_types + "\nlet ^world = {\n" + body + "\n} in\n\n" + use)
print("layout", LAYOUT, [(m, len(t.split("\n"))) for m, t in named], file=sys.stderr)
open(sys.argv[1], "w").write(out)
print(len(out.split("\n")), "lines")
