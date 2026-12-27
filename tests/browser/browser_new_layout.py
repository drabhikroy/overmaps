# Checks the 1.2.0 layout in a real browser: the search box on Home, a map that draws by itself and only once, the three tabs, zooming and moving the map, the
# Next to other cities section, the sample maps, and the order of the page on a phone. Run with: tests/with_app.sh python3 tests/browser/browser_new_layout.py
import os, sys, time
from playwright.sync_api import sync_playwright
os.makedirs("tests/shots", exist_ok=True); bad = []
def ok(name, cond, extra=""):
    print(("PASS " if cond else "FAIL ") + name, str(extra)[:220], flush=True)
    if not cond: bad.append(name)
URL = "http://127.0.0.1:%s/" % os.environ.get("PORT", "8765")
BOX = "(function(){var i=document.querySelector('#map img').getBoundingClientRect(),b=document.querySelector('#map').parentNode.getBoundingClientRect();return {x:i.left-b.left,y:i.top-b.top,w:i.width,h:i.height,bw:b.width,bh:b.height}})()"
WATCH = """window.pics = 0; new MutationObserver(function (l) { l.forEach(function (r) { r.addedNodes.forEach(function (n) { if (n.tagName === 'IMG') window.pics++; }); if (r.type === 'attributes') window.pics++; }); })
           .observe(document.querySelector('#map'), {childList: true, subtree: true, attributes: true, attributeFilter: ['src']})"""
def idle(pg, s=1.2):
    time.sleep(.6); pg.wait_for_function("!document.documentElement.classList.contains('shiny-busy')", timeout=120000); time.sleep(s)
with sync_playwright() as p:
    exe = os.environ.get("CHROME"); b = p.chromium.launch(args=["--no-sandbox"], **({"executable_path": exe} if exe else {}))
    cx = b.new_context(viewport={"width": 1440, "height": 900}); pg = cx.new_page(); errs = []; pg.on("pageerror", lambda e: errs.append(str(e)))
    pg.goto(URL); pg.wait_for_selector("#home_q", timeout=60000); time.sleep(2)
    ok("every picture on Home loads", pg.evaluate("Array.from(document.querySelectorAll('.home img')).map(function (i) { i.loading = 'eager'; return i; }).length") == 9)
    time.sleep(1); ok("no broken picture", pg.evaluate("Array.from(document.querySelectorAll('.home img')).every(function (i) { return i.naturalWidth > 0; })"))
    pg.evaluate(WATCH); pg.fill("#home_q", "Elkins"); pg.keyboard.press("Enter"); pg.wait_for_selector("#map img", timeout=120000); idle(pg, 4)
    ok("Home hands the place over and the map draws by itself", pg.input_value("#query") == "Elkins" and pg.evaluate("document.documentElement.dataset.page") == "current")
    ok("the first map is drawn once", pg.evaluate("window.pics") <= 2, pg.evaluate("window.pics"))
    r = pg.evaluate("(function(){var d=document.querySelector('#draw').getBoundingClientRect(),q=document.querySelector('#download').getBoundingClientRect();return [d.bottom,q.bottom,innerHeight]})()"); ok("Draw map and Download are in view", max(r[:2]) <= r[2], r)
    ok("sixteen icons load", pg.evaluate("Array.from(document.querySelectorAll('#view .vi')).filter(function (i) { return i.naturalWidth > 0; }).length") == 16)
    f = pg.evaluate(BOX); ok("Map frames the drawing larger than the poster", f["w"] > f["bh"] * .8 * 1.1, f)
    pg.click(".map-mode button[data-mode=poster]"); time.sleep(.6); q = pg.evaluate(BOX); ok("Poster shows the whole sheet clear of the buttons", q["x"] >= 0 and q["y"] >= 50 and q["y"] + q["h"] <= q["bh"] + 1, q)
    pg.click(".map-mode button[data-mode=map]"); time.sleep(.6); pg.click(".map-zoom button[data-zoom=in]"); time.sleep(.6); z = pg.evaluate(BOX); ok("the plus button zooms in", z["w"] > f["w"] * 1.3, z["w"] / f["w"])
    m = pg.query_selector("#map").evaluate("e => { var r = e.parentNode.getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; }")
    pg.mouse.move(*m); pg.mouse.down(); pg.mouse.move(m[0] + 90, m[1] + 40, steps=6); pg.mouse.up(); time.sleep(.3); d = pg.evaluate(BOX); ok("dragging moves the map", abs(d["x"] - z["x"] - 90) < 3 and abs(d["y"] - z["y"] - 40) < 3, (d["x"] - z["x"], d["y"] - z["y"]))
    pg.focus("#map"); pg.keyboard.press("ArrowLeft"); time.sleep(.5); ok("the arrow keys move the map", abs(pg.evaluate(BOX)["x"] - d["x"] - 60) < 3)
    pg.mouse.wheel(0, -240); time.sleep(.4); ok("the wheel zooms and the page stays put", pg.evaluate(BOX)["w"] > d["w"] * 1.1 and pg.evaluate("scrollY") == 0)
    pg.click(".map-zoom button[data-zoom=fit]"); time.sleep(.6); g = pg.evaluate(BOX); ok("Fit goes back to the start", abs(g["w"] - f["w"]) < 2 and abs(g["x"] - f["x"]) < 2, (g, f))
    pg.evaluate("document.querySelector('#inspect').click()"); idle(pg); pg.mouse.click(m[0] + 40, m[1] + 30); pg.wait_for_function("document.querySelector('#stats').innerText.indexOf('Speed limit') >= 0", timeout=20000); time.sleep(1)
    ok("a clicked street is highlighted on the map", pg.evaluate("document.querySelectorAll('#map .hl-line').length") > 0)
    h = pg.evaluate("(function(){var s=document.querySelector('#map .hl-svg').getBoundingClientRect(),i=document.querySelector('#map img').getBoundingClientRect();return Math.abs(s.left-i.left)+Math.abs(s.width-i.width)})()"); ok("the highlight sits on the picture", h < 2, h)
    pg.evaluate("document.querySelector('#inspect').click()"); idle(pg)
    ok("four scales compare the place with other cities", pg.evaluate("document.querySelectorAll('.scale').length") == 4 and pg.evaluate("document.querySelectorAll('.scale:first-child .scale-dot').length") == 4)
    pg.evaluate("window.pics = 0"); t = time.time(); pg.click("#view label:has(input[value=direction])"); pg.wait_for_function("window.pics > 0", timeout=60000); print("     another map type took %.1f s" % (time.time() - t)); idle(pg); ok("another map type draws once", pg.evaluate("window.pics") <= 2, pg.evaluate("window.pics"))
    ok("the chosen type is described", "Direction." in pg.inner_text(".view-blurb"))
    for tab in ("style", "export", "map"):
        pg.click(".side-tabs a[data-value=%s]" % tab); time.sleep(.6); pg.screenshot(path="tests/shots/layout_%s.png" % tab)
        w = pg.evaluate("(function(){var c=document.querySelector('.side-tabs .tab-content');return c.scrollWidth-c.clientWidth})()"); ok("the %s tab fits its panel" % tab, w <= 0, w)
    for wd, ht in ((1440, 900), (1280, 720), (1000, 800), (700, 900), (390, 844)):
        pg.set_viewport_size({"width": wd, "height": ht}); time.sleep(1.5); pg.screenshot(path="tests/shots/layout_%d.png" % wd, full_page=True)
        g = pg.evaluate(BOX); ok("the map refits at %d" % wd, g["bw"] > 280 and g["bh"] > 250 and g["w"] > 200, g); ok("no sideways scrolling at %d" % wd, pg.evaluate("document.documentElement.scrollWidth <= innerWidth + 1"))
    o = pg.evaluate("['.side-place', '.map-card', '.side-tabs', '.stats-slot'].map(function (s) { return document.querySelector(s).getBoundingClientRect().top; })"); ok("on a phone the order is place, map, tabs, figures", o == sorted(o), o)
    p2 = cx.new_page(); p2.on("pageerror", lambda e: errs.append(str(e))); p2.goto(URL); p2.wait_for_selector(".sample"); time.sleep(2); p2.evaluate(WATCH); p2.click(".sample >> nth=1"); p2.wait_for_selector("#map img", timeout=120000); idle(p2, 5); idle(p2, 2)
    ok("a sample map settles after at most one redraw", p2.evaluate("window.pics") <= 3, p2.evaluate("window.pics"))      # the map type it asks for can arrive a moment after the place
    ok("a sample map opens with its own map type", p2.evaluate("document.querySelector('input[name=view]:checked').value") == "nature" and p2.input_value("#query") == "Morgantown, West Virginia"); p2.screenshot(path="tests/shots/layout_sample.png")
    p2.click(".navbar a[data-value=home]"); time.sleep(.5); p2.click(".sample-wide >> nth=2"); idle(p2, 2); ok("a historical sample opens its set", p2.evaluate("document.documentElement.dataset.page") == "history" and p2.is_visible("#d_draw"))
    for ht in (900, 640):      # the panel must scroll to its last control with the buttons still in view
        p2.set_viewport_size({"width": 1440, "height": ht}); p2.click(".navbar a[data-value=current]"); p2.click(".side-tabs a[data-value=map]"); time.sleep(1.5)
        r = p2.evaluate("() => { var c = document.querySelector(innerHeight <= 720 ? '#sb > .sidebar-content' : '.side-tabs .tab-content'); c.scrollTop = 1e6; var l = [...document.querySelectorAll('.side-tabs .tab-pane.active button, .side-tabs .tab-pane.active input')].filter(e => e.offsetParent).pop(); var f = document.querySelector('.side-foot').getBoundingClientRect(); return [c.scrollTop > 0, l.getBoundingClientRect().bottom <= f.top + 1, f.bottom <= innerHeight + 1]; }")
        ok("the side panel scrolls to its end at height %d" % ht, all(r), r)
    ok("no script errors", not errs, errs); b.close()
sys.exit(1 if bad else 0)
