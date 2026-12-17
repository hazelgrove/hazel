import sys, re, os
HISTORY = open(os.path.join(os.path.dirname(os.path.abspath(__file__)), 'history_livelit.hz')).read()
R = os.path.expanduser("~/hazeljs-examples-ports/pinball/rules")
pre = open(f"{R}/preamble.hz").read().rstrip()
rules = open(f"{R}/Pinball.hz").read().rstrip()
indent = lambda s: "\n".join(("  " + l) if l.strip() else l for l in s.split("\n"))
head = '''# Pinball, a livelit (^ticket(994)) #
# Pinball's rules are hazeljs-examples' pinball/rules: ten boards as #
# data, and one step of the game, 1/60 of a second. Here they are the #
# members of a user-defined livelit, with what the page's JavaScript #
# did around them (the frame loop, the keys, the drawing) written in #
# Hazel too: a tick each animation frame, the flipper and plunger keys, #
# and the table drawn as SVG. Play it at the bottom of the slide: hold #
# the buttons under the table, or click the table and use the keys, Left #
# or Z, Right or /, and Down held to pull the plunger, then let go. #

'''
members = '''
  # ---- The livelit: its model, its actions, and what it does with them ---- #
  # The model: the board; the play (Ready before the first tick, so the #
  # use's text needs no game written out); the keys (the buttons held and #
  # the plunger: held, how far pulled, the launch the next step takes); the #
  # window's height; the strikes being drawn; and the log (the wall clock, #
  # when this game began, and every finished game: the dataset) #
  # (^ticket(1002)) and the robot: on or off, and its plan, kept across steps #
  # (the buttons it holds, for how many more steps, and the launch it pulls) #
  type Keys = (left = Bool, right = Bool, pulling = Bool, pull = Float, launch = Float, bot = Bool, hold = Float, bl = Bool, br = Bool, bpull = Float, hist = Bool);
  type Strike = (Float, Float, Float, Float, Float);
  type Log = (clock = Float, started = Float, history = [Row]);
  type Model = (board = Float, play = Play, keys = Keys, win_h = Float, strikes = [Strike], log = Log);
  type Action = + Tick(Float) + KeyDown(String) + KeyUp(String) + NewGame(Float) + Resize(Float, Float) + Robot + History;
  # What a use means to the program: a query, given how often it may be #
  # refreshed (seconds; the editor reads the shortest period written as a #
  # number where the use's variable is applied). The current game, and #
  # the dataset: every finished game #
  type Current = (board = String, score = Float, balls = Float, over = Bool, seconds = Float, games = Float);
  type Expansion = Float -> (current = Current, history = [Row]);

  let bot_keys : Bool -> Keys = fun on -> (left = false, right = false, pulling = false, pull = 0., launch = 0., bot = on, hold = 0., bl = false, br = false, bpull = 0., hist = false);
  let no_keys : Keys = bot_keys(false);
  let with_bot : (Keys, Float, Bool, Bool, Float) -> Keys = fun (k, hold, l, r, pull) ->
    (left = k.left, right = k.right, pulling = k.pulling, pull = k.pull, launch = k.launch, bot = k.bot, hold = hold, bl = l, br = r, bpull = pull, hist = k.hist);
  let fresh : (Float, Float, Log) -> Model = fun (i, wh, log) ->
    (board = i, play = Ready, keys = no_keys, win_h = wh, strikes = [], log = log);
  let init = Pure(fresh(0., 0., (clock = 0., started = 0., history = [])));
  let with_play : (Model, Play, [Strike], Log) -> Model = fun (m, p, ss, log) ->
    (board = m.board, play = p, keys = m.keys, win_h = m.win_h, strikes = ss, log = log);
  let with_keys : (Model, Keys) -> Model = fun (m, k) ->
    (board = m.board, play = m.play, keys = k, win_h = m.win_h, strikes = m.strikes, log = m.log);
  let with_win : (Model, Float) -> Model = fun (m, h) ->
    (board = m.board, play = m.play, keys = m.keys, win_h = h, strikes = m.strikes, log = m.log);

  let is_left : String -> Bool = fun k -> k == "ArrowLeft" || k == "z" || k == "Z";
  let is_right : String -> Bool = fun k -> k == "ArrowRight" || k == "/";
  let is_plunger : String -> Bool = fun k -> k == "ArrowDown" || k == " ";

  # ---- Strikes: no sound yet, so a strike is seen. One step's change in #
  # the ball's speed, less what gravity adds, is the push a surface gave #
  # it: past a threshold, a strike, its direction the surface's normal, #
  # at the ball's edge against it. Each kept 12 steps, the newest first #
  let recent : ([Strike], Float) -> [Strike] = fun (ss, t) -> use Float in
    case ss
    | [] => []
    | (x, y, nx, ny, t0) :: rest => if t - t0 < 12 then (x, y, nx, ny, t0) :: recent(rest, t) else recent(rest, t)
    end;
  let struck : (Model, Game, Game) -> [Strike] = fun (m, g, g2) -> use Float in
    let kept = recent(m.strikes, g2.t) in
    if g.warp > 0 || g2.warp > 0 then kept else
    let dvx = g2.vx - g.vx in
    let dvy = g2.vy - g.vy - board(m.board).gravity in
    let mag = sqrt(dvx * dvx + dvy * dvy) in
    if mag < 2500 then kept else
    let nx = dvx / mag in
    let ny = dvy / mag in
    (g2.x / 1000 - 12 * nx, g2.y / 1000 - 12 * ny, nx, ny, g2.t) :: kept;

  # One frame, at wall-clock time `now` (milliseconds since the epoch): a #
  # game starts at its first frame; one that ends adds its row #
  # the row a game makes when it ends, or when it is left for a new one (Matthew: "every time I say new game --- I expect #
  # to see a new row in the history"); a finished one was recorded when it ended #

  # ---- 🤖 Hazel plays (^ticket(1002)): pinball's robot, hazeljs-examples #
  # pinball/robot.js, in Hazel. Near a flipper it tries each choice (no #
  # flip, left, right, both) held 6 steps, plays each on with the simple #
  # rule for 70 more, and takes the one that keeps the ball and sends it #
  # highest; in the launch lane it pulls the plunger ---- #
  let fabs : Float -> Float = fun x -> if x <. 0. then 0. -. x else x;
  let has_hit : ([Float], Float) -> Bool = fun (hs, v) -> case hs | [] => false | h :: rest => h ==. v || has_hit(rest, v) end;
  let bot_lost : (Game, Game) -> Bool = fun (g, g2) -> g2.over || g2.balls <. g.balls || has_hit(g2.hits, 2000.);
  # the simple rule: flip a flipper when the ball comes down along its outer part #
  let bot_simple : ([Flipper], Game, Bool, Bool) -> (Bool, Bool) = fun (fs, g, l, r) ->
    case fs
    | [] => (l, r)
    | f :: rest =>
      let x = g.x /. 1000. in let y = g.y /. 1000. in
      let ux = f.side *. cos(0.5) in let uy = sin(0.5) in
      let d = (x -. f.x) *. ux +. (y -. f.y) *. uy in
      let p = (x -. f.x) *. (0. -. uy) *. f.side +. (y -. f.y) *. ux *. f.side in
      let hit = d >. 0.3 *. f.len && d <. f.len +. 18. && fabs(p) <. 40. && g.vy /. 1000. >. 0.3 in
      bot_simple(rest, g, l || (hit && f.side >. 0.), r || (hit && !(f.side >. 0.)))
    end;
  let bot_gain : (Game, Game, Float) -> Float = fun (g, a, top) -> 100000. -. top /. 1000. +. (a.score -. g.score) /. 50.;
  # after the choice's hold: the simple rule, k steps on, from a #
  let bot_ahead : (Float, Board, Game, Game, Float, Float, Float) -> Float = fun (i, bo, g, a, top, hold, k) ->
    if k >=. 70. then bot_gain(g, a, top) else
    let (l0, r0) = bot_simple(bo.flippers, a, false, false) in
    let hold1 = (if hold >. 0. then hold -. 1. else if l0 || r0 then 8. else 0.) in
    let keep = hold1 >. 0. && !(l0 || r0) in
    let b = step(i, a, (if keep then a.x <. 300000. else l0), (if keep then !(a.x <. 300000.) else r0), 0.) in
    if bot_lost(a, b) then k *. 1000. -. 1000000. else
    let top2 = (if b.y <. top then b.y else top) in
    if b.warp >. 0. then bot_gain(g, b, top2) else bot_ahead(i, bo, g, b, top2, hold1, k +. 1.);
  # a choice's worth: lost within its hold, the worst; lost later, by how long it lasted; kept, by how high and the points #
  let bot_hold : (Float, Board, Game, Game, Float, Bool, Bool, Float) -> Float = fun (i, bo, g, a, top, l, r, k) ->
    if k >=. 6. then bot_ahead(i, bo, g, a, top, 0., 0.) else
    let b = step(i, a, l, r, 0.) in
    if bot_lost(a, b) then k -. 2000000. else
    bot_hold(i, bo, g, b, (if b.y <. top then b.y else top), l, r, k +. 1.);
  let bot_worth : (Float, Board, Game, Bool, Bool) -> Float = fun (i, bo, g, l, r) ->
    bot_hold(i, bo, g, g, g.y, l, r, 0.) -. (if l || r then 0.5 else 0.);
  let near_flipper : ([Flipper], Game) -> Bool = fun (fs, g) ->
    case fs
    | [] => false
    | f :: rest =>
      let dx = g.x /. 1000. -. f.x in let dy = g.y /. 1000. -. f.y in
      dx *. dx +. dy *. dy <. 22500. || near_flipper(rest, g)
    end;
  # one step's buttons and launch, and the keys with the robot's plan #
  let bot_choose : (Float, Board, Game, Keys) -> (Bool, Bool, Float, Keys) = fun (i, bo, g, k) ->
    if g.over || g.warp >. 0. then (false, false, 0., k) else
    if g.x >. 545000. && g.y >. 900000. && fabs(g.vy) <. 2000. then
      (let pull = (if k.bpull >. 0. then k.bpull else 55. +. floor(g.t *. 7.) -. 45. *. floor(floor(g.t *. 7.) /. 45.)) in
       (false, false, pull, with_bot(k, 0., false, false, pull)))
    else if k.hold >. 0. then (k.bl, k.br, 0., with_bot(k, k.hold -. 1., k.bl, k.br, 0.))
    else if !near_flipper(bo.flippers, g) then (false, false, 0., with_bot(k, 0., false, false, 0.))
    else
      let n = bot_worth(i, bo, g, false, false) in
      let lf = bot_worth(i, bo, g, true, false) in
      let rt = bot_worth(i, bo, g, false, true) in
      let bt = bot_worth(i, bo, g, true, true) in
      let (l, r) = (if lf >. n && lf >=. rt && lf >=. bt then (true, false)
                    else if rt >. n && rt >. lf && rt >=. bt then (false, true)
                    else if bt >. n && bt >. lf && bt >. rt then (true, true) else (false, false)) in
      (l, r, 0., with_bot(k, 5., l, r, 0.));

  let game_row : (Model, Game) -> Row = fun (m, g) ->
    (date = m.log.started, board = board(m.board).name, seconds = (m.log.clock -. m.log.started) /. 1000., score = g.score);
  let count_rows : [Row] -> Float = fun rs -> case rs | [] => 0. | _ :: rest => 1. +. count_rows(rest) end;
  # ---- 📜 make history (Matthew, 2026-12-11: "the goal isn't to win, it's #
  # to create a history quickly"): no flipper is ever pressed, every ball #
  # is launched at once as hard as it goes, 30 steps a frame (a bound in #
  # work: no look-ahead), and a game that ends, or passes 2 minutes of game #
  # time, adds its row and the next board's game begins #
  let in_lane : Game -> Bool = fun g -> g.x >. 545000. && g.y >. 900000. && fabs(g.vy) <. 2000.;
  let run_fast : (Float, Game, Float) -> Game = fun (i, g, n) ->
    if n <=. 0. || g.over then g else run_fast(i, step(i, g, false, false, if in_lane(g) then 100. else 0.), n -. 1.);
  let history_tick : (Model, Game, Float) -> Model = fun (m, g, now) ->
    let g2 = run_fast(m.board, g, 30.) in
    if g2.over || g2.t >. 7200. then
      (let row = (date = m.log.started, board = board(m.board).name, seconds = g2.t /. 60., score = g2.score) in
       let next = (if m.board >=. 9. then 0. else m.board +. 1.) in
       with_keys(fresh(next, m.win_h, (clock = now, started = now, history = row :: m.log.history)), m.keys))
    else with_play(m, Playing(g2), [], (clock = now, started = m.log.started, history = m.log.history));
  let tick : (Model, Float) -> Model = fun (m, now) ->
    let k = m.keys in
    case m.play
    | Ready => with_play(m, Playing(start(m.board)), m.strikes, (clock = now, started = now, history = m.log.history))
    | Playing(g) =>
      if k.hist then history_tick(m, g, now) else
      if g.over then with_play(m, m.play, m.strikes, (clock = now, started = m.log.started, history = m.log.history)) else
      # (^ticket(1002)) with the robot on, it holds the buttons #
      let (bl, br, launch, k) = (if k.bot then bot_choose(m.board, board(m.board), g, k) else (k.left, k.right, k.launch, k)) in
      let g2 = step(m.board, g, bl, br, launch) in
      let ended = g2.over in
      let row = (date = m.log.started, board = board(m.board).name, seconds = (now -. m.log.started) /. 1000., score = g2.score) in
      let log = (clock = now, started = m.log.started, history = (if ended then row :: m.log.history else m.log.history)) in
      let keys = (left = k.left, right = k.right, pulling = k.pulling,
                  pull = (if k.pulling then (if k.pull >=. 98. then 100. else k.pull +. 2.) else k.pull), launch = 0.,
                  bot = k.bot, hold = k.hold, bl = k.bl, br = k.br, bpull = k.bpull, hist = k.hist) in
      with_keys(with_play(m, Playing(g2), struck(m, g, g2), log), keys)
    end;

  let update = fun m : Model -> fun a : Action -> Pure(
    let k = m.keys in
    case a
    | Tick(now) => tick(m, now)
    | KeyDown(key) =>
      with_keys(m, (left = k.left || is_left(key), right = k.right || is_right(key),
                    pulling = k.pulling || is_plunger(key), pull = k.pull, launch = k.launch,
                    bot = (if key == "r" || key == "R" then !k.bot else k.bot), hold = 0., bl = false, br = false, bpull = 0., hist = k.hist))
    | KeyUp(key) =>
      let released = k.pulling && is_plunger(key) in
      with_keys(m, (left = k.left && !is_left(key), right = k.right && !is_right(key),
                    pulling = k.pulling && !is_plunger(key), pull = (if released then 0. else k.pull),
                    launch = (if released then (if k.pull <. 1. then 1. else k.pull) else k.launch),
                    bot = k.bot, hold = k.hold, bl = k.bl, br = k.br, bpull = k.bpull, hist = k.hist))
    | NewGame(i) =>
      let history = (case m.play | Playing(g) => (if g.over then m.log.history else game_row(m, g) :: m.log.history) | Ready => m.log.history end) in
      with_keys(fresh(i, m.win_h, (clock = m.log.clock, started = m.log.clock, history = history)), bot_keys(k.bot))
    | Resize(_, h) => with_win(m, h)
    | Robot => with_keys(m, bot_keys(!k.bot))
    | History => with_keys(m, (left = false, right = false, pulling = false, pull = 0., launch = 0., bot = false, hold = 0., bl = false, br = false, bpull = 0., hist = !k.hist))
    end);

  # The subscriptions: a tick each animation frame, with the wall clock's #
  # time (for the dataset's dates), and the window's size. The keys are #
  # the table's own (click it first), so typing never reaches the code #
  let subs = fun m : Model ->
    Sub.batch([Sub.animation_frame_clock(fun t -> Tick(t)),
               Sub.on_resize(fun (w, h) -> Resize(float_of_int(w), float_of_int(h)))]);

  # A button held down: pressed on the mouse's down, let go on its up or #
  # when the mouse leaves it #
  let hold = fun (label : String, key : String) ->
    Html.button([Attr.on_mouse_down(fun _ -> KeyDown(key)), Attr.on_mouse_up(fun _ -> KeyUp(key)),
                 Attr.on_mouse_leave(KeyUp(key)), Attr.style([("min-width", "4.5em"), ("padding", "0.4em")])],
                [Html.text(label)]);

  # ---- Drawing: the table as SVG, 600 by 1000 units, y down ---- #
  let num : Float -> String = fun x -> string_of_int(int_of_float(x));
  let at = fun (k : String, x : Float) -> Attr.create(k, num(x));
  # a piece on a mezzanine (level 1) in bright gold, outlined dark brown, a cousin of the paler gold ball up there but not it; on the table, the board's own colours (Matthew: "color-code the obstacles depending on their level", "a variation of the ball that's different -- add stroked outlines at least", "like bright gold, with outlines") #
  let mez_fill : String = "#ffc400";
  let mez_edge : String = "#5c3d00";
  # a line drawn, with a dark outline under it on a mezzanine #
  let level_line : (Float, Float, Float, Float, Float, String, Float) -> [Html.T] = fun (x1, y1, x2, y2, level, ink, wd) ->
    let line = fun (col : String, width : Float) ->
      Html.node("line", [at("x1", x1), at("y1", y1), at("x2", x2), at("y2", y2), Attr.create("stroke", col),
                         at("stroke-width", width), Attr.create("stroke-linecap", "round")], []) in
    if level >=. 1. then [line(mez_edge, wd +. 4.), line(mez_fill, wd)] else [line(ink, wd)];
  let draw_walls : ([Wall], String) -> [Html.T] = fun (ws, ink) ->
    case ws
    | [] => []
    | v :: rest => level_line(v.ax, v.ay, v.bx, v.by, v.level, ink, if v.kick >. 0. then 6. else 4.) @ draw_walls(rest, ink)
    end;
  let draw_bumpers : ([Bumper], [Track], Float, String) -> [Html.T] = fun (bs, ts, t, glow) ->
    case bs
    | [] => []
    | p :: rest =>
      let (x, y, _, _) = spot(ts, p, t) in
      let up = p.level >=. 1. in
      Html.node("circle", [at("cx", x), at("cy", y), at("r", p.r), Attr.create("fill", if up then mez_fill else glow),
                           Attr.create("fill-opacity", if up then "0.85" else "0.7"), Attr.create("stroke", if up then mez_edge else "none"),
                           Attr.create("stroke-width", "3")], [])
        :: draw_bumpers(rest, ts, t, glow)
    end;
  let draw_flippers : ([Flipper], [Float], String) -> [Html.T] = fun (fs, angles, ink) ->
    case (fs, angles)
    | (f :: frest, a :: arest) =>
      let (tx, ty) = tip(f, a /. 1000.) in
      level_line(f.x, f.y, tx, ty, f.level, ink, 14.) @ draw_flippers(frest, arest, ink)
    | _ => []
    end;
  # Links (portals, wire ramps, lifts, holes), drawn as the page draws #
  # them, and the ball along one while the rules hold it (warp steps left) #
  let nth_f : ([Float], Float) -> Float = fun (xs, i) -> use Float in
    case xs | [] => 0 | x :: rest => if i <= 0 then x else nth_f(rest, i - 1) end;
  let len_f : [Float] -> Float = fun xs -> use Float in case xs | [] => 0 | _ :: rest => 1 + len_f(rest) end;
  let along : ([Float], Float, Float, Float) -> (Float, Float) = fun (path, u, tx, ty) -> use Float in
    let n = len_f(path) / 2 in
    if n < 2 then (tx, ty) else
    let f = u * (n - 1) in
    let i = floor(f) in
    let k = f - i in
    let j = (if i + 1 >= n then i else i + 1) in
    let ax = nth_f(path, 2 * i) in
    let ay = nth_f(path, 2 * i + 1) in
    let bx = nth_f(path, 2 * j) in
    let by = nth_f(path, 2 * j + 1) in
    (ax + (bx - ax) * k, ay + (by - ay) * k);
  let points : [Float] -> String = fun xs ->
    case xs | x :: y :: rest => num(x) ++ "," ++ num(y) ++ " " ++ points(rest) | _ => "" end;
  # whether (px, py) is inside an outline given as x and y in turn: a ray to the right crosses its edges an odd number of times #
  let outline_pairs : [Float] -> [(Float, Float)] = fun xs ->
    case xs | x :: y :: rest => (x, y) :: outline_pairs(rest) | _ => [] end;
  let crossings : ([(Float, Float)], (Float, Float), Float, Float) -> Bool = fun (ps, first, px, py) -> use Float in
    case ps
    | [] => false
    | a :: rest =>
      let (ax, ay) = a in
      let (bx, by) = (case rest | [] => first | b :: _ => b end) in
      let above_a = ay > py in
      let above_b = by > py in
      let straddles = (if above_a then !above_b else above_b) in
      let crosses = straddles && px < ax + (py - ay) * (bx - ax) / (by - ay) in
      let others = crossings(rest, first, px, py) in
      (if crosses then !others else others)
    end;
  let inside_outline : ([Float], Float, Float) -> Bool = fun (xs, px, py) ->
    let ps = outline_pairs(xs) in
    case ps | [] => false | first :: _ => crossings(ps, first, px, py) end;
  let portal_at : ([Portal], Float) -> Portal = fun (ps, k) -> use Float in
    case ps | [] => link(0, 0, 0, 0, 0, 0, 0, 0, 0, 40, 0, 0, []) | x :: rest => if k <= 0 then x else portal_at(rest, k - 1) end;
  let draw_links : ([Portal], String) -> [Html.T] = fun (ps, glow) -> use Float in
    case ps
    | [] => []
    | p :: rest =>
      (if p.kind == 0 then
         [Html.node("circle", [at("cx", p.x), at("cy", p.y), at("r", p.r), Attr.create("fill", "none"), Attr.create("stroke", glow), Attr.create("stroke-width", "4")], []),
          Html.node("circle", [at("cx", p.tx), at("cy", p.ty), Attr.create("r", "8"), Attr.create("fill", "none"), Attr.create("stroke", glow), Attr.create("stroke-dasharray", "4 4")], [])]
       else
         [Html.node("polyline", [Attr.create("points", points(p.path)), Attr.create("fill", "none"),
                                 Attr.create("stroke", if p.kind == 3 then glow else "#e2e8f0"), Attr.create("stroke-width", "3"),
                                 Attr.create("stroke-opacity", "0.45"), Attr.create("stroke-dasharray", if p.kind == 3 then "3 7" else "none")], []),
          Html.node("circle", [at("cx", p.x), at("cy", p.y), at("r", p.r), Attr.create("fill", "none"), Attr.create("stroke", "#e2e8f0"), Attr.create("stroke-width", "2.5")], [])])
      @ draw_links(rest, glow)
    end;
  # where the ball is drawn: its place, or along the link that holds it #
  let ball_at : (Board, Game) -> (Float, Float) = fun (b, g) -> use Float in
    if g.warp > 0 && g.gate >= 0 then
      let p = portal_at(b.portals, g.gate) in
      let hold = (if p.hold > 0 then p.hold else 40) in
      let u = (hold - g.warp) / hold in
      (if p.kind == 0 then (p.x + (p.tx - p.x) * u, p.y + (p.ty - p.y) * u) else along(p.path, u, p.tx, p.ty))
    else (g.x / 1000, g.y / 1000);
  # on a ramp (a link with a path), lines out to each side of the ball, across its direction of travel, teal, with two fainter #
  # pairs behind it (Matthew: "collision lines that are colored differently, and go out to each side (perpendicular to the #
  # direction of travel)") #
  let rung_side = fun (x, y, nx, ny, a, d) : (Float, Float, Float, Float, Float, Float) -> use Float in
    Html.node("line", [at("x1", x + d * nx * 15), at("y1", y + d * ny * 15), at("x2", x + d * nx * 30), at("y2", y + d * ny * 30),
                       Attr.create("stroke", "#7ef9ff"), Attr.create("stroke-width", "3"), Attr.create("stroke-linecap", "round"),
                       Attr.create("stroke-opacity", string_of_float(a))], []);
  let rung : (Float, Float, Float, Float, Float) -> [Html.T] = fun (x, y, nx, ny, a) -> use Float in
    [rung_side(x, y, nx, ny, a, 1), rung_side(x, y, nx, ny, a, 0 - 1)];
  # the ball's fill, its opacity, its edge and the edge's dashes: on a mezzanine, under one, or elsewhere on the table. Three ways #
  # (Matthew: "I want the ball to look different under the mez. than when its on the other parts of the lower board") #
  let ball_look : (Bool, Bool) -> (String, String, String, String) = fun (up, inside) ->
    if up then ("#ffd166", "1", "#b8860b", "none")
    else if inside then ("#8a93b8", "0.55", "#e8e8e8", "4 3")
    else ("#e8e8e8", "1", "#888888", "none");
  # the pair of lines across the path, some steps behind the ball #
  let ramp_rung : (Portal, Float, Float) -> [Html.T] = fun (p, left, behind) -> use Float in
    let hold = (if p.hold > 0 then p.hold else 40) in
    let u = (hold - left - behind) / hold in
    let u0 = (if u < 0 then 0 else u) in
    let u1 = (if u0 + 0.03 > 1 then 1 else u0 + 0.03) in
    let (x0, y0) = along(p.path, u0, p.tx, p.ty) in
    let (x1, y1) = along(p.path, u1, p.tx, p.ty) in
    let dx = x1 - x0 in
    let dy = y1 - y0 in
    let len = sqrt(dx * dx + dy * dy) in
    (if len < 0.001 then [] else rung(x0, y0, 0 - dy / len, dx / len, 0.9 - behind / 8));
  let ramp_lines : (Board, Game) -> [Html.T] = fun (b, g) -> use Float in
    if g.warp > 0 && g.gate >= 0 then
      let p = portal_at(b.portals, g.gate) in
      (if p.kind == 0 then [] else ramp_rung(p, g.warp, 0) @ ramp_rung(p, g.warp, 3) @ ramp_rung(p, g.warp, 6))
    else [];
  # a strike drawn: seven thin lines from where the ball met the surface, #
  # fanned into it (from straight in to nearly along it, either way), #
  # moving outward and fading over its 12 steps #
  let fan : [(Float, Float)] = [(0.17, 0. -. 0.98), (0.64, 0. -. 0.77), (0.94, 0. -. 0.34), (1., 0.), (0.94, 0.34), (0.64, 0.77), (0.17, 0.98)];
  let strike_lines : (Float, Float, Float, Float, Float, [(Float, Float)]) -> [Html.T] = fun (x, y, nx, ny, a, cs) -> use Float in
    case cs
    | [] => []
    | (c, sn) :: rest =>
      let dx = (0 - nx) * c + (0 - ny) * sn in
      let dy = (0 - ny) * c + nx * sn in
      let r1 = 3 + 3 * a in
      let r2 = r1 + 16 - a in
      Html.node("line", [at("x1", x + dx * r1), at("y1", y + dy * r1), at("x2", x + dx * r2), at("y2", y + dy * r2),
                         Attr.create("stroke", "#ffffff"), Attr.create("stroke-width", "3"), Attr.create("stroke-linecap", "round"),
                         Attr.create("stroke-opacity", string_of_float(1 - a / 12))], [])
        :: strike_lines(x, y, nx, ny, a, rest)
    end;
  let draw_strikes : ([(Float, Float, Float, Float, Float)], Float) -> [Html.T] = fun (ss, t) -> use Float in
    case ss
    | [] => []
    | (x, y, nx, ny, t0) :: rest => strike_lines(x, y, nx, ny, t - t0, fan) @ draw_strikes(rest, t)
    end;
  let table = fun (b : Board, g : Game, pull : Float, strikes : [(Float, Float, Float, Float, Float)]) ->
    Html.node("svg", [Attr.create("viewBox", "0 0 600 1000"),
                      Attr.style([("height", "max(400px, min(1000px, calc(100vh - 240px)))"), ("aspect-ratio", "3 / 5"),
                                  ("background", b.bg), ("border-radius", "8px")])],
      (case b.glass | [] => [] | _ => [Html.node("polygon", [Attr.create("points", points(b.glass)), Attr.create("fill", b.glow),
                                     Attr.create("fill-opacity", "0.07"), Attr.create("stroke", b.glow), Attr.create("stroke-opacity", "0.5")], [])] end) @
      draw_links(b.portals, b.glow) @
      draw_walls(b.walls, b.ink) @ draw_bumpers(b.bumpers, b.tracks, g.t, b.glow) @ draw_flippers(b.flippers, g.flips, b.ink) @
      [Html.node("rect", [Attr.create("x", "551"), at("y", 968. +. pull *. 0.22), Attr.create("width", "24"), Attr.create("height", "10"),
                          Attr.create("fill", b.ink)], []),
       let (bx, by) = ball_at(b, g) in
       let look = ball_look(g.lv >=. 1., inside_outline(b.glass, bx, by)) in
       let (fill, opacity, edge, dash) = look in
       Html.node("circle", [at("cx", bx), at("cy", by), Attr.create("r", "12"), Attr.create("fill", fill),
                            Attr.create("fill-opacity", opacity), Attr.create("stroke", edge),
                            Attr.create("stroke-dasharray", dash), Attr.create("stroke-width", "2")], [])] @
      ramp_lines(b, g) @ draw_strikes(strikes, g.t));

  # "new game", emphasized when the game is over (Matthew: "let's have the new game button show up emphasized somehow") #
  let new_game_style : Bool -> [(String, String)] = fun over ->
    if over then [("background", "#ffd166"), ("color", "#3b2a00"), ("font-weight", "700"), ("border", "2px solid #b8860b"),
                  ("box-shadow", "0 0 0 3px rgba(255, 209, 102, 0.45)"), ("padding", "0.3em 0.8em")]
    else [];
  let view = fun m : Model -> Pure(
    let b = board(m.board) in
    let g = (case m.play | Ready => start(m.board) | Playing(g) => g end) in
    Html.div([Attr.style([("display", "flex"), ("gap", "0.8em"), ("align-items", "flex-start"), ("font-family", "system-ui, sans-serif")])], [
      Html.div([Attr.create("tabindex", "0"), Attr.title("click, then: Left or Z, Right or /, hold Down to pull, R the robot"),
                Attr.on_key_down(fun (e : Attr.KeyEvent) -> KeyDown(e.key)),
                Attr.on_key_up(fun (e : Attr.KeyEvent) -> KeyUp(e.key)),
                Attr.style([("display", "flex"), ("flex-direction", "column"), ("gap", "0.4em"), ("align-items", "center")])], [
        table(b, g, m.keys.pull, m.strikes),
        Html.div([Attr.style([("display", "flex"), ("gap", "0.4em")])], [
          hold("◀ flip", "ArrowLeft"), hold("launch", "ArrowDown"), hold("flip ▶", "ArrowRight"),
          Html.button([Attr.on_click(Robot), Attr.title("pinball's robot, in Hazel, plays (R)")], [Html.text(if m.keys.bot then "🤖 stop" else "🤖 Hazel plays")]),
          Html.button([Attr.on_click(History), Attr.title("plays to finish games fast, not to win: no flippers, every ball launched at once, 30 steps a frame; each finished game a row in the history")], [Html.text(if m.keys.hist then "📜 stop" else "📜 make history")])
        ])
      ]),
      Html.div([Attr.style([("display", "flex"), ("flex-direction", "column"), ("gap", "0.4em")])], [
        Html.div([Attr.style([("font-weight", "600")])], [Html.text(b.name)]),
        Html.div([], [Html.text("score " ++ num(g.score))]),
        Html.div([], [Html.text("balls " ++ num(g.balls) ++ (if g.over then ", game over" else ""))]),
        Html.div([], [Html.text("games played " ++ num(count_rows(m.log.history)))]),
        Html.button([Attr.on_click(NewGame(m.board)), Attr.style(new_game_style(g.over))], [Html.text("new game")]),
        Html.button([Attr.on_click(NewGame(if m.board >=. 9. then 0. else m.board +. 1.))], [Html.text("next board")])
      ])
    ]));

  let expand = Functional(fun m : Model -> fun (every : Float) ->
    let g = (case m.play | Ready => start(m.board) | Playing(g) => g end) in
    (current = (board = board(m.board).name, score = g.score, balls = g.balls, over = g.over,
                seconds = (m.log.clock -. m.log.started) /. 1000., games = count_rows(m.log.history)),
     history = m.log.history));
  # The table is as tall as the window allows, up to 1,000 pixels (CSS, #
  # below); the block the editor sets aside is a literal, so the editor #
  # reads it without running anything, and as big as that table needs #
  let shape = Block(80, 40)
'''
MODE = sys.argv[2] if len(sys.argv) > 2 else "ast"
if MODE == "aside":
    head = head.replace("# Pinball, a livelit (^ticket(994)) #", """# Pinball, its model foreign (^ticket(994), ^ticket(1074)) #
# The same game as Livelits / Pinball, its state FOREIGN data: the #
# livelit's init allocates it with foreign_new, which answers a #
# ForeignRef, and the model is that ref. The editor keeps the state in #
# a store beside the program, steps it with the livelit's update #
# (foreign_get, a step, foreign_set) and draws it with its view #
# (compiled, unless the link says ?jit_update=off or ?jit_view=off), #
# and does not write it into the text: no frame re-runs the statics, #
# the elaboration or the worker. To the program a use is a query: #
# score(2.) asks at most every 2 seconds, and a field read of it #
# (q.history) reads the data at a checkpoint: its history table below #
# fills as games finish. #""")
    # (^ticket(1074)) the history table's zone is foreign: a ref in its model's zone field
    def hrep(text, a, b):
        assert text.count(a) == 1, (a, text.count(a))
        return text.replace(a, b)
    HISTORY = hrep(HISTORY, "  type Model = (zone = Zone, rows = SpliceRef);", "  type Model = (zone = ForeignRef, rows = SpliceRef);")
    HISTORY = hrep(HISTORY, "  let init = do r <- new_splice((AnyT, None)) in Pure((zone = Boulder, rows = r));",
                   "  let init = do z <- foreign_new(Boulder) in do r <- new_splice((AnyT, None)) in Pure((zone = z, rows = r));")
    HISTORY = hrep(HISTORY, "  let update = fun m : Model -> fun a : Action -> Pure((zone = a, rows = m.rows));",
                   "  let update = fun m : Model -> fun a : Action -> do _u <- foreign_set(m.zone, a) in Pure(m);")
    HISTORY = hrep(HISTORY, "    do v <- eval_splice(m.rows) in\n    Pure(case v | Some(Val(rows)) => table((m.zone, rows)) | _ => table((m.zone, [])) end);",
                   "    do z <- foreign_get(m.zone) in\n    do v <- eval_splice(m.rows) in\n    Pure(case v | Some(Val(rows)) => table((z, rows)) | _ => table((z, [])) end);")
    HISTORY = hrep(HISTORY, "  let expand = Functional(fun m : Model -> m.zone);",
                   "  let expand = Functional(fun m : Model -> foreign_query(m.zone, fun z -> z, 1.));")
    tail = '''} in

# A table. Its model is the ref init answered: the id foreign_new #
# allocated, and the state as of then. The editor keeps the live state #
# under that id; this text does not change as the game is played #
let score = ^^livelit(^pinball(ForeignRef("5f0c2a9e-6b1d-4c37-9a8e-2d41b7c3e994", (board = 0., play = Ready, keys = (left = false, right = false, pulling = false, pull = 0., launch = 0., bot = false, hold = 0., bl = false, br = false, bpull = 0., hist = false), win_h = 0., strikes = [], log = (clock = 0., started = 0., history = []))))) in

# A query: the current game and every finished game, at most 2 seconds #
# stale. q is the query, not the data: q.history and q.current below #
# are the reads #
let q = score(2.) in
'''+HISTORY+'''# The history, in the zone its switch picks, the zone foreign too (a #
# ref in the model's zone field): a click redraws the table and leaves #
# the text alone; its rows stay a splice of the program's (q.history), #
# refreshed from each run #
let zone = ^^livelit(^history((zone = ForeignRef("3b8e1f60-2c4d-4a7e-9f15-6d0a2e7c9994", Boulder), rows = (q.history)))) in
q.current
'''
else:
    tail = '''} in

# A table, its state in the text. The expansion is the score: #
let score = ^^livelit(^pinball((board = 0., play = Ready, keys = (left = false, right = false, pulling = false, pull = 0., launch = 0., bot = false, hold = 0., bl = false, br = false, bpull = 0., hist = false), win_h = 0., strikes = [], log = (clock = 0., started = 0., history = [])))) in

# A query: the current game and every finished game #
let q = score(2.) in
'''+HISTORY+'''# The history, in the zone its switch picks: #
let zone = ^^livelit(^history((zone = Boulder, rows = (q.history)))) in
q.current
'''
# the rules' last member must end with ';' to be followed by more members
rules_m = rules if rules.rstrip().endswith(";") else rules.rstrip() + ";"
body = indent(rules_m) + "\n" + members
if MODE == "aside":
    # (^ticket(1074)) the state is foreign: Model is the ref, the record is State
    def rep1(text, a, b):
        assert text.count(a) == 1, (a, text.count(a))
        return text.replace(a, b)
    body = re.sub(r"\bModel\b", "State", body)
    body = rep1(body, "  type State = (board", "  # The game's state, foreign data; the model is the ref to it #\n  type Model = ForeignRef;\n  type State = (board")
    body = rep1(body, "  type Expansion = Float -> (current = Current, history = [Row]);",
                "  type Expansion = Float -> (foreign_ref = ForeignRef, period = Float, project = State -> (current = Current, history = [Row]));")
    body = rep1(body, "  let init = Pure(fresh(0., 0., (clock = 0., started = 0., history = [])));",
                "  # init allocates the state #\n  let init = foreign_new(fresh(0., 0., (clock = 0., started = 0., history = [])));")
    # the step and the drawing are helpers with their types written, so each is checked against its type as the
    # member was (a helper that answers a command, Pure(...), has no type to be checked against, and the checker
    # then works out the whole table's type from its parts: the page did not load)
    LAB = os.environ.get("LAB", "")
    STEP_PLAIN, DRAW_PLAIN = LAB != "c", LAB != "b"
    body = rep1(body, "  let update = fun m : State -> fun a : Action -> Pure(",
                "  let step_state : State -> Action -> State = fun m -> fun a -> (" if STEP_PLAIN else "  let step_state = fun m : State -> fun a : Action -> Pure(")
    body = rep1(body, "  # The subscriptions: a tick each animation frame",
                "  # update reads the state, steps it and stores it; the model, the ref, #\n  # is as it was #\n"
                "  let update = fun r : Model -> fun a : Action ->\n    do m <- foreign_get(r) in\n"
                + ("    do _u <- foreign_set(r, step_state(m)(a)) in\n    Pure(r);\n\n" if STEP_PLAIN else "    do m2 <- step_state(m)(a) in\n    do _u <- foreign_set(r, m2) in\n    Pure(r);\n\n") +
                "  # The subscriptions: a tick each animation frame")
    body = rep1(body, "  let subs = fun m : State ->", "  let subs = fun _r : Model ->")
    body = rep1(body, "  let view = fun m : State -> Pure(", "  let draw_state : State -> (Html.T) = fun m -> (" if DRAW_PLAIN else "  let draw_state = fun m : State -> Pure(")
    body = rep1(body, "  let expand = Functional(fun m : State -> fun (every : Float) ->\n",
                ("  let view = fun r : Model ->\n    do m <- foreign_get(r) in\n    Pure(draw_state(m));\n\n" if DRAW_PLAIN else "  let view = fun r : Model ->\n    do m <- foreign_get(r) in\n    draw_state(m);\n\n") +
                "  # expand builds the program's query: the ref, how stale an answer #\n  # may be, and a projection from the state to what the program reads #\n"
                "  let expand = Functional(fun r : Model -> fun (every : Float) ->\n    (foreign_ref = r, period = every, project = fun m : State ->\n")
    body = rep1(body, "     history = m.log.history));\n", "     history = m.log.history)));\n")
out = head + pre + "\n# How a game is going, before its first step and after #\ntype Play = + Ready + Playing(Game) in\n# A finished game: when it began (milliseconds since the epoch, UTC), the #\n# board, how long it lasted (seconds) and its score. The dataset is these #\ntype Row = (date = Float, board = String, seconds = Float, score = Float) in\n\nlet ^pinball = {\n" + body + tail
open(sys.argv[1], "w").write(out)
print(len(out.splitlines()), "lines")
