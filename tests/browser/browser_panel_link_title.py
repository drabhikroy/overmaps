# Checks four things a unit test cannot see: the figures beside the map really show, a clicked street shows its details, a pasted link draws its map, and a poster
# title is drawn once. Run with: tests/with_app.sh python3 tests/browser/browser_panel_link_title.py
import os, sys, time
from playwright.sync_api import sync_playwright
os.makedirs("tests/shots", exist_ok=True); bad = []
def ok(name, cond, extra=""):
    print(("PASS " if cond else "FAIL ") + name, str(extra)[:200], flush=True)
    if not cond: bad.append(name)
URL = "http://127.0.0.1:%s/" % os.environ.get("PORT", "8765")
with sync_playwright() as p:
    exe = os.environ.get("CHROME"); b = p.chromium.launch(args=["--no-sandbox"], **({"executable_path": exe} if exe else {}))
    pg = b.new_context(viewport={"width": 1440, "height": 900}).new_page(); errs = []; pg.on("pageerror", lambda e: errs.append(str(e)))
    pg.goto(URL); pg.wait_for_selector("#go_current", timeout=60000); time.sleep(2); pg.click("#go_current"); time.sleep(.5)
    pg.fill("#query", "Elkins"); pg.click("#find"); pg.wait_for_selector(".place-card", timeout=20000); time.sleep(1.5)
    pg.click("#draw"); pg.wait_for_selector("#map img", timeout=120000); pg.wait_for_selector("#stats .stat-value", timeout=30000); time.sleep(3)
    ok("the figures show beside the map", pg.is_visible("#stats .stat-value"), pg.inner_text("#stats")[:60].replace("\n", " "))
    pg.evaluate("document.querySelector('#inspect').click()"); time.sleep(1.5); r = pg.query_selector("#map img").bounding_box()
    pg.mouse.click(r["x"] + r["width"] * .5, r["y"] + r["height"] * .52)
    for _ in range(40):                                                     # the first click also measures the drawing, which takes a few seconds
        if "Speed limit" in pg.inner_text("#stats"): break
        time.sleep(.5)
    ok("a clicked street shows its details", "Speed limit" in pg.inner_text("#stats")); pg.evaluate("document.querySelector('#inspect').click()"); time.sleep(1)
    pg.click(".side-tabs a[data-value=export]"); pg.wait_for_selector("#share_url", timeout=20000); link = pg.input_value("#share_url"); pg.click(".side-tabs a[data-value=style]"); time.sleep(.5)
    pg.evaluate("""var i0 = document.querySelector('#map img'), first = i0.src.length + i0.src.slice(-300);
                   window.pics = new Set(); new MutationObserver(function () { var i = document.querySelector('#map img'); var k = i && i.src.length + i.src.slice(-300); if (k && k !== first) window.pics.add(k); })
                   .observe(document.querySelector('#map'), {childList: true, subtree: true, attributes: true, attributeFilter: ['src']})""")
    pg.locator("#poster_title").press_sequentially("Where the Tygart bends", delay=280); time.sleep(9)
    ok("a typed title is drawn once", pg.evaluate("window.pics.size") == 1, pg.evaluate("window.pics.size"))
    for w, h in ((1440, 900), (1280, 720), (1000, 800), (390, 844)):
        pg.set_viewport_size({"width": w, "height": h}); time.sleep(2.5); pg.screenshot(path="tests/shots/panel_%d.png" % w)
        gap = pg.evaluate("""(function () { var m = document.querySelector('#map').parentNode.getBoundingClientRect(), s = document.querySelector('#stats').getBoundingClientRect();
                             return {map: m.height, clear: s.left >= m.right - 1 || s.top >= m.bottom - 1, narrow: Math.min.apply(null, Array.from(document.querySelectorAll('#stats .stat')).map(function (e) { return e.offsetWidth; }))}; })()""")
        ok("map and figures both fit at %d" % w, gap["map"] > 290 and gap["clear"] and gap["narrow"] > 110, gap)
        if w < 760: pg.evaluate("document.querySelector('#map').scrollIntoView()"); time.sleep(.5); pg.screenshot(path="tests/shots/panel_%d.png" % w)
        ok("no sideways scrolling at %d" % w, pg.evaluate("document.documentElement.scrollWidth <= window.innerWidth + 1"))
    p2 = b.new_context(viewport={"width": 1440, "height": 900}).new_page(); p2.goto(URL); time.sleep(3); p2.click("#go_current"); time.sleep(.5)
    p2.fill("#query", link.replace("v=hierarchy", "v=direction").replace("s=classic", "s=dusk").replace("127.0.0.1", "10.9.8.7")); p2.keyboard.press("Enter")
    p2.wait_for_selector("#map img", timeout=120000); time.sleep(4); p2.screenshot(path="tests/shots/pasted_link.png")
    ok("a link pasted from another computer draws its map", p2.evaluate("document.querySelector('input[name=view]:checked').value") == "direction" and p2.input_value("#query") == "Elkins", p2.input_value("#query"))
    ok("no script errors", not errs, errs); b.close()
sys.exit(1 if bad else 0)
