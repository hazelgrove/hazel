#!/usr/bin/env python3
"""Pinball's history table in Firefox (^ticket(1014)): Matthew saw 20 games in the store and the table still saying
"No finished games yet" (2026-12-11), where Chromium shows the rows. Loads the slide in a real Firefox, presses
📜 make history, and every 5 s for a minute reads: the rows in the history table, "games played", and the page's
foreign counters (globalThis.hazelLivelitAside: checkpoints run, written into the text, skipped as untyped). Writes a
screenshot at the end. Exits non-zero when games finished and no row showed.

    python3 scripts/foreign_history_firefox.py --port 8111 --slide livelits-pinball-foreign-model --shot ff.png
"""
import argparse
import json
import os
import sys
import time

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import deck_regress as D  # noqa: E402

READ = r"""
  const a = globalThis.hazelLivelitAside ? JSON.parse(JSON.stringify(globalThis.hazelLivelitAside)) : null;
  const leaf = re => [...document.querySelectorAll('.user-livelit *')].filter(e => e.children.length == 0 && re.test(e.textContent)).map(e => e.textContent);
  return {
    livelits: document.querySelectorAll('.user-livelit').length,
    rows: [...document.querySelectorAll('.user-livelit tr')].map(t => t.textContent.slice(0, 60)),
    played: leaf(/^games played/),
    empty: leaf(/^No finished games/).length,
    errors: [...document.querySelectorAll('.livelit-user-error')].map(e => e.textContent.slice(0, 200)),
    aside: a && {steps: a.checkpoint_steps, commits: a.checkpoint_commits, untyped: a.checkpoint_untyped,
                 step_ms: a.checkpoint_step_ms, updates: a.updates, views: a.views},
    logs: (window.__logs || []).slice(-30),
  };
"""

HOOK = r"""
  if (!window.__logs) { window.__logs = [];
    for (const k of ['log', 'warn', 'error']) { const o = console[k].bind(console);
      console[k] = (...xs) => { window.__logs.push(k + ': ' + xs.map(String).join(' ').slice(0, 300)); o(...xs); }; }
    window.addEventListener('error', e => window.__logs.push('onerror: ' + e.message));
    window.addEventListener('unhandledrejection', e => window.__logs.push('rejection: ' + String(e.reason).slice(0, 300)));
  }
  return true;
"""


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--port", type=int, default=8111)
    ap.add_argument("--slide", default="livelits-pinball-foreign-model")
    ap.add_argument("--shot", default="ff-history.png")
    ap.add_argument("--out", default="ff-history.json")
    a = ap.parse_args()
    d = D.Driver(a.port, 4455)
    readings = []
    try:
        d.goto(f"/?slide={a.slide}&fresh=1&frames=timer")
        t0 = time.time()
        while time.time() - t0 < 240:
            time.sleep(3)
            r = d.js("return document.querySelectorAll('.user-livelit').length >= 2 && !document.querySelector('.loading')", timeout=120)
            if r:
                break
        print(f"drawn after {time.time() - t0:.0f} s", flush=True)
        d.js(HOOK)
        time.sleep(3)
        clicked = d.js("const b = [...document.querySelectorAll('button')].find(b => /make history/.test(b.textContent)); if (b) b.click(); return !!b")
        print("📜 pressed:", clicked, flush=True)
        for i in range(12):
            time.sleep(5)
            r = d.js(READ)
            readings.append(r)
            print(json.dumps({k: r[k] for k in ["rows", "played", "empty", "aside", "errors"]})[:600], flush=True)
        print("logs:", json.dumps(readings[-1]["logs"], indent=1)[:4000])
        d.shot(a.shot)
    finally:
        d.quit()
        json.dump(readings, open(a.out, "w"), indent=1)
    last = readings[-1] if readings else {}
    played = "".join(last.get("played", []))
    if last.get("empty") and any(c.isdigit() and c != "0" for c in played):
        print("FAIL: games finished, and the history table shows none")
        sys.exit(1)


if __name__ == "__main__":
    main()
