"""(^ticket(1002)) How long a game slide takes to load by a deep link, by where the link puts the caret: none, the game's
use, inside the livelit's definition (Matthew's link put the caret at 709, inside pinball's definition once lines were
added above it, and the page stayed on its loading screen). Each link in a fresh Firefox; done when the game's robot
buttons are on the page, or 150 s. Writes deeplink-load.json.
  python3 scripts/deeplink_load.py --origin https://build.hazel.org/<branch> --out deeplink-load.json"""
import argparse, json, os, subprocess, sys, time
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import deck_regress as D  # noqa: E402

LINKS = [("pinball, no caret", "?slide=livelits-pinball-state-aside&fresh=1"),
         ("pinball, caret on the use (723)", "?slide=livelits-pinball-state-aside&fresh=1&caret=723,1"),
         ("pinball, caret in the definition (709)", "?slide=livelits-pinball-state-aside&fresh=1&caret=709,1"),
         ("pinball, caret in the definition (700)", "?slide=livelits-pinball-state-aside&fresh=1&caret=700,5"),
         ("gnome dig, no caret", "?slide=livelits-gnome-dig-state-aside&fresh=1"),
         ("gnome dig, caret on the use (1146)", "?slide=livelits-gnome-dig-state-aside&fresh=1&caret=1146,1"),
         ("gnome dig, caret in the definition (1135)", "?slide=livelits-gnome-dig-state-aside&fresh=1&caret=1135,1")]

def main():
    ap = argparse.ArgumentParser(); ap.add_argument("--origin", required=True); ap.add_argument("--out", default="deeplink-load.json")
    a = ap.parse_args()
    out = []
    for j, (name, q) in enumerate(LINKS):
        # (a fresh geckodriver port each time, and no Firefox left from the last link: a hung page kept the last one)
        subprocess.run(["pkill", "-f", "firefox"], capture_output=True); time.sleep(2)
        d = D.Driver(8111, 4444 + j); d.origin = a.origin.rstrip("/")
        t0 = time.time(); rec = {"link": name, "query": q}
        try:
            d.goto("/" + q)
            ok = None
            while time.time() - t0 < 150:
                try:
                    ok = d.js("return [...document.querySelectorAll('button')].some(b => /Hazel plays|flat out|at your pace/.test(b.textContent))", timeout=20)
                except Exception as e:
                    rec["last_error"] = str(e)[:120]
                if ok: break
                time.sleep(1)
            rec["loaded"] = bool(ok); rec["seconds"] = round(time.time() - t0, 1)
            try:
                rec["title"] = d.js("return document.title", timeout=10)
                rec["loading_screen"] = d.js("return /loading/i.test(document.body.innerText.slice(0, 200))", timeout=10)
            except Exception as e:
                rec["probe_error"] = str(e)[:120]
        except Exception as e:
            rec["error"] = str(e)[:200]
        finally:
            try: d.quit()
            except Exception: pass
        print(json.dumps(rec), flush=True); out.append(rec)
    json.dump(out, open(a.out, "w"), indent=1)

if __name__ == "__main__":
    main()
