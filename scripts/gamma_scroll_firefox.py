#!/usr/bin/env python3
"""Gamma in Firefox (PR #2698): can an unfolded entry taller than the box be scrolled to its top?

In Firefox, Gamma has `scroll-snap-type: y mandatory` and each entry `scroll-snap-align: end`, so a scroll could
snap back to an entry's end. This opens the served build in headless Firefox (geckodriver), puts the caret on a
token, opens Gamma, unfolds one long entry (the builtin alias ColorRoles, in every program's context), then scrolls
the box to the entry's top twice: by setting scrollTop, and by mouse-wheel steps up from its end. After each it
waits for any snap to settle and reports whether the entry's first line is inside the box, with a screenshot.

  python3 scripts/gamma_scroll_firefox.py --port 8000 --out gamma-ff [--entry ColorRoles]

Then it scrolls down from the entry's top by wheel steps, which should read down the entry, not snap past it.
Exits 1 if the first line cannot be brought into view either way, or a step down snaps past the entry."""
import argparse, base64, json, os, subprocess, sys, time, urllib.error, urllib.request

ap = argparse.ArgumentParser()
ap.add_argument("--port", type=int, default=8000)
ap.add_argument("--wd-port", type=int, default=4448)
ap.add_argument("--out", default="gamma-ff")
ap.add_argument("--entry", default="ColorRoles")
a = ap.parse_args()
os.makedirs(a.out, exist_ok=True)


class Driver:
    def __init__(self):
        self.base = f"http://127.0.0.1:{a.wd_port}"
        self.proc = subprocess.Popen(["geckodriver", "--port", str(a.wd_port)],
                                     stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        for _ in range(40):
            time.sleep(0.5)
            try:
                urllib.request.urlopen(self.base + "/status", timeout=2)
                break
            except Exception:
                pass
        else:
            raise SystemExit("geckodriver did not start")
        caps = {"capabilities": {"alwaysMatch": {"browserName": "firefox", "moz:firefoxOptions": {
            "args": ["-headless", "-width", "1400", "-height", "900"]}}}}
        r = self.req("POST", "/session", caps)
        if "sessionId" not in r.get("value", {}):
            raise SystemExit("session failed: " + json.dumps(r)[:300])
        self.sid = r["value"]["sessionId"]
        caps = r["value"].get("capabilities", {})
        print(json.dumps({"browser": caps.get("browserName"), "version": caps.get("browserVersion")}), flush=True)

    def req(self, method, path, body=None, timeout=90):
        data = json.dumps(body).encode() if body is not None else None
        rq = urllib.request.Request(self.base + path, data=data, method=method,
                                    headers={"Content-Type": "application/json"})
        try:
            with urllib.request.urlopen(rq, timeout=timeout) as f:
                return json.loads(f.read().decode())
        except urllib.error.HTTPError as e:
            return json.loads(e.read().decode())

    def js(self, script, *args):
        r = self.req("POST", f"/session/{self.sid}/execute/sync", {"script": script, "args": list(args)})
        v = r.get("value")
        if isinstance(v, dict) and "error" in v and "message" in v:
            raise RuntimeError(v["message"][:500])
        return v

    def click_at(self, x, y):
        self.req("POST", f"/session/{self.sid}/actions", {"actions": [{
            "type": "pointer", "id": "m", "parameters": {"pointerType": "mouse"}, "actions": [
                {"type": "pointerMove", "x": int(x), "y": int(y), "duration": 0},
                {"type": "pointerDown", "button": 0}, {"type": "pointerUp", "button": 0}]}]})

    def wheel(self, x, y, dy):
        self.req("POST", f"/session/{self.sid}/actions", {"actions": [{
            "type": "wheel", "id": "w", "actions": [
                {"type": "scroll", "x": int(x), "y": int(y), "deltaX": 0, "deltaY": int(dy), "duration": 100}]}]})

    def shot(self, name):
        v = self.req("GET", f"/session/{self.sid}/screenshot").get("value")
        if isinstance(v, str):
            with open(os.path.join(a.out, name), "wb") as f:
                f.write(base64.b64decode(v))

    def quit(self):
        try:
            self.req("DELETE", f"/session/{self.sid}")
        finally:
            self.proc.terminate()


# The box, the unfolded entry, and where the entry's first line (its name row) is against the box
STATE = """
const box = document.querySelector('#page > .context-inspector');
if (!box) return {box: false};
const entry = [...box.querySelectorAll('.context-entry')].find(e => {
  const n = e.querySelector('.name'); return n && n.textContent.trim() === arguments[0]; });
const b = box.getBoundingClientRect();
const out = {box: true, entries: box.querySelectorAll('.context-entry').length,
  snap: getComputedStyle(box).scrollSnapType, scrollTop: Math.round(box.scrollTop),
  scrollHeight: box.scrollHeight, clientHeight: box.clientHeight,
  boxRect: [Math.round(b.left), Math.round(b.top), Math.round(b.right), Math.round(b.bottom)]};
if (!entry) return out;
const e = entry.getBoundingClientRect();
const head = (entry.querySelector('.entry-head') || entry).getBoundingClientRect();
Object.assign(out, {found: true, unfolded: entry.classList.contains('unfolded'),
  entryHeight: Math.round(e.height), entryTop: Math.round(e.top - b.top), entryOffsetTop: entry.offsetTop,
  lines: entry.querySelector('.entry-typ') ? entry.querySelector('.entry-typ').innerText.split('\\n').length : 1,
  snapAlign: getComputedStyle(entry).scrollSnapAlign,
  firstLineVisible: head.top >= b.top - 1 && head.bottom <= b.bottom + 1});
return out;
"""

d = Driver()
result = {"entry": a.entry}
try:
    d.req("POST", f"/session/{d.sid}/url", {"url": f"http://localhost:{a.port}/"})
    t0 = time.time()
    while time.time() - t0 < 180:
        if d.js("return document.querySelectorAll('#main .token').length") > 0:
            break
        time.sleep(1)
    result["load_s"] = round(time.time() - t0, 1)
    time.sleep(2)
    # A caret on a token of the program (not in the inspectors), then Gamma open on it
    tokens = d.js("""return [...document.querySelectorAll('#main .token')].filter(t =>
        !t.closest('#cursor-inspector, .context-inspector') && /\\w/.test(t.textContent)).slice(0, 12).map(t => {
        const r = t.getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2, t.textContent]; })""")
    for x, y, text in tokens:
        d.click_at(x, y)
        time.sleep(1)
        if not d.js("return !!document.querySelector('.gamma.visible')"):
            d.js("const g = document.querySelector('.gamma'); g && g.click();")
            time.sleep(1)
        st = d.js(STATE, a.entry)
        if st.get("found"):
            result["caret_on"] = text
            break
    else:
        d.shot("no-gamma.png")
        raise SystemExit("Gamma did not show " + a.entry + ": " + json.dumps(st))
    result["folded"] = d.js(STATE, a.entry)
    # Unfold the entry by its toggle
    d.js("""const e = [...document.querySelectorAll('#page > .context-inspector .context-entry')].find(e =>
        e.querySelector('.name').textContent.trim() === arguments[0]); e.querySelector('.unfold').click();""", a.entry)
    time.sleep(2)
    result["unfolded"] = d.js(STATE, a.entry)
    d.shot("unfolded.png")

    # 1. scrollTop set to the entry's top
    d.js("""const box = document.querySelector('#page > .context-inspector');
        const e = box.querySelector('.context-entry.unfolded'); box.scrollTop = e.offsetTop;""")
    time.sleep(2)
    result["by_scrollTop"] = d.js(STATE, a.entry)
    d.shot("by-scrollTop.png")

    # 2. wheel steps up from the entry's end, as a reader would scroll
    d.js("""const box = document.querySelector('#page > .context-inspector');
        const e = box.querySelector('.context-entry.unfolded');
        box.scrollTop = e.offsetTop + e.offsetHeight - box.clientHeight;""")
    time.sleep(2)
    result["at_end"] = d.js(STATE, a.entry)
    x0, y0, x1, y1 = result["at_end"]["boxRect"]
    steps = []
    for i in range(80):
        d.wheel((x0 + x1) / 2, (y0 + y1) / 2, -60)
        time.sleep(0.4)
        st = d.js(STATE, a.entry)
        steps.append(st["scrollTop"])
        if st.get("firstLineVisible"):
            break
    time.sleep(2)  # any snap after the last step
    result["by_wheel"] = d.js(STATE, a.entry)
    result["by_wheel"]["steps"] = steps
    d.shot("by-wheel.png")
    # 3. wheel steps down from the entry's top, as a reader would read it: each step should move the box about
    # one step, not snap past the entry's body to its end (seen in the first run: one step went 0 -> 2724)
    d.js("""const box = document.querySelector('#page > .context-inspector');
        box.scrollTop = box.querySelector('.context-entry.unfolded').offsetTop;""")
    time.sleep(2)
    down = [d.js(STATE, a.entry)["scrollTop"]]
    for i in range(10):
        d.wheel((x0 + x1) / 2, (y0 + y1) / 2, 60)
        time.sleep(0.6)
        down.append(d.js(STATE, a.entry)["scrollTop"])
    time.sleep(2)
    down.append(d.js(STATE, a.entry)["scrollTop"])
    jumps = [b - a_ for a_, b in zip(down, down[1:])]
    result["down_from_top"] = {"steps": down, "largest_jump": max(jumps), "reads_down": max(jumps) < 200 and down[-1] > down[0]}
    d.shot("down-from-top.png")
finally:
    json.dump(result, open(os.path.join(a.out, "result.json"), "w"), indent=1)
    print(json.dumps(result, indent=1), flush=True)
    d.quit()

top = result.get("by_scrollTop", {}).get("firstLineVisible") and result.get("by_wheel", {}).get("firstLineVisible")
down = result.get("down_from_top", {}).get("reads_down")
print("FIRST LINE REACHABLE" if top else "FIRST LINE NOT REACHABLE", flush=True)
print("READS DOWN FROM THE TOP" if down else "A STEP DOWN SNAPS PAST THE ENTRY", flush=True)
ok = top and down
sys.exit(0 if ok else 1)
