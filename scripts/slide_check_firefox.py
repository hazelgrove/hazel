#!/usr/bin/env python3
"""(^ticket(1018)) Game slides in Firefox (Matthew's Firefox, 2026-12-12: Gnome World stopped at "Exception during
Calculate: Stack overflow"; Firefox's stack is smaller than Chrome's). Each slide loaded cold; once it draws or fails,
the frame counters after a few seconds, a screenshot, and, on the error screen, the JavaScript stack of the exception
(the page's "Rethrow exception" pressed with a listener in place), which with a --debuginfo build names the recursion.

  python3 scripts/slide_check_firefox.py --port 8111 --out dir slug [slug ...]"""
import argparse, json, os, sys, time
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from deck_regress import Driver

ap = argparse.ArgumentParser()
ap.add_argument("--port", type=int, default=8111)
ap.add_argument("--wd-port", type=int, default=4447)
ap.add_argument("--out", default="ff-check")
ap.add_argument("slugs", nargs="+")
a = ap.parse_args()
os.makedirs(a.out, exist_ok=True)
d = Driver(a.port, a.wd_port)
STATE = """
const ll = document.querySelector('.user-livelit');
const err = [...document.querySelectorAll('h1, h2, h3, div, p')].find(e => /Exception during/.test(e.textContent || '') && e.children.length < 4);
return {title: document.title, loading: !!document.querySelector('.loading'), drawn: !!(ll && ll.querySelector('canvas, svg, table, button')),
        error: err ? (err.closest('div') || err).innerText.slice(0, 300) : null, ticks: window.hazelLivelitTicks || null,
        aside: window.hazelLivelitAside ? {updates: window.hazelLivelitAside.updates, views: window.hazelLivelitAside.views} : null};
"""
results = []
for slug in a.slugs:
    t0 = time.time()
    st, blocked = None, []
    try:
        d.goto(f"/?slide={slug}&fresh=1")
    except Exception as e:  # (run 48995155593: the navigation itself waited past 90 s for the load event)
        blocked.append({"at_s": 0, "for_s": round(time.time() - t0, 1), "why": "goto " + type(e).__name__})
        print(json.dumps({"slug": slug, "blocked": blocked[-1]}), flush=True)
    # (12-12: Gnome World held Firefox's main thread past a 90 s WebDriver call; wait up to 10 minutes, noting
    # each stretch the page did not answer, so the log says whether it is slow or stuck)
    while time.time() - t0 < 600:
        time.sleep(1)
        t1 = time.time()
        try:
            st = d.js(STATE, timeout=60) or {}
        except Exception as e:
            blocked.append({"at_s": round(t1 - t0, 1), "for_s": round(time.time() - t1, 1), "why": type(e).__name__})
            print(json.dumps({"slug": slug, "blocked": blocked[-1]}), flush=True)
            st = {}
            continue
        if st.get("error") or (st.get("drawn") and not st.get("loading")): break
    st["load_s"] = round(time.time() - t0, 1)
    st["blocked"] = blocked
    if not st.get("title"):
        print(json.dumps({"slug": slug, "gave_up_s": st["load_s"], "blocked": blocked}), flush=True)
        results.append({"slug": slug, **st})
        continue
    if st.get("error"):
        # (execute/sync cannot wait on a promise in every driver: listen, click, then read in a second call)
        d.js("window.__errs = []; window.addEventListener('error', e => window.__errs.push(String((e.error && e.error.stack) || e.message)));"
             "const b = [...document.querySelectorAll('button')].find(b => /Rethrow/.test(b.textContent)); try { b && b.click(); } catch (e) { window.__errs.push(String(e.stack || e)); }")
        time.sleep(2)
        st["stack"] = d.js("return window.__errs || []")
    else:
        time.sleep(6)
        st["after"] = d.js(STATE)
    d.shot(os.path.join(a.out, f"{slug}.png"))
    results.append({"slug": slug, **st})
    print(json.dumps({"slug": slug, **{k: (v if k != "stack" else [s[:4000] for s in (v or [])]) for k, v in st.items()}}), flush=True)
d.quit()
json.dump(results, open(os.path.join(a.out, "results.json"), "w"), indent=1)
