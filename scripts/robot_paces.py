"""(^ticket(1002)) The games' robot paces in a real Firefox, on a runner: each aside slide loaded, then each pace switched
on in turn ("at your pace", "flat out") and the page read every 2 s: the score line, the frames (hazelFrames), and how
long a trivial script takes to answer (a page that stops answering is the failure being looked for; on the laptop it
froze the session, 2026-12-08). Writes robot-paces.json.
  python3 scripts/robot_paces.py --port 8111 --out robot-paces.json"""
import argparse, json, os, sys, time
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import deck_regress as D  # noqa: E402

SLIDES = [("pinball", "livelits-pinball-state-aside", r"score \d+|balls \d+|games played \d+"),
          ("gnome dig", "livelits-gnome-dig-state-aside", r"score \d+|gems left \d+|level \d+|lives \d+")]
PACES = [("at your pace", "at your pace"), ("flat out", "flat out")]

def sample(d, pat):
    t0 = time.time()
    try:
        v = d.js(f"""const r = window.hazelFrames ? hazelFrames.report() : null; if (window.hazelFrames) hazelFrames.reset();
                     return {{text: (document.body.innerText.match(/{pat}/g) || []).join(' '),
                             fps: r && r.fps, busy50: r && r.busy.p50, busy95: r && r.busy.p95, maxgap: r && r.interval.max}};""",
                 timeout=30)
        return {"answer_s": round(time.time() - t0, 2), **(v or {})}
    except Exception as e:
        return {"answer_s": round(time.time() - t0, 2), "error": str(e)[:200]}

def main():
    ap = argparse.ArgumentParser(); ap.add_argument("--port", type=int, default=8111); ap.add_argument("--out", default="robot-paces.json"); ap.add_argument("--origin", default="")
    a = ap.parse_args()
    out = []
    for name, slide, pat in SLIDES:
        for pace, label in PACES:
            d = D.Driver(a.port, 4444)
            if a.origin: d.origin = a.origin.rstrip("/")
            rec = {"game": name, "pace": pace, "samples": []}
            try:
                d.goto(f"/?slide={slide}&fresh=1")
                ok = D.wait_for(d, "return [...document.querySelectorAll('button')].some(b => /flat out/.test(b.textContent))", 180)
                rec["loaded"] = bool(ok)
                rec["clicked"] = d.js(f"""const b = [...document.querySelectorAll('button')].find(b => b.textContent.includes({json.dumps(label)}));
                                         if (b) b.click(); return !!b;""", timeout=30)
                for i in range(15):
                    time.sleep(2)
                    s = sample(d, pat); s["t"] = (i + 1) * 2; rec["samples"].append(s)
                    print(name, pace, json.dumps(s), flush=True)
            except Exception as e:
                rec["error"] = str(e)[:300]; print(name, pace, "ERROR", e, flush=True)
            finally:
                try: d.quit()
                except Exception: pass
            out.append(rec)
    json.dump(out, open(a.out, "w"), indent=1)

if __name__ == "__main__":
    main()
