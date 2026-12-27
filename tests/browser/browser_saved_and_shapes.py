# Checks poster shapes, saved maps, the place report, map data, and a download that can be canceled.
# Run with: OVERMAPS_SLOW=6 tests/with_app.sh python3 tests/browser/browser_saved_and_shapes.py
import os, sys, time, json, zipfile
from playwright.sync_api import sync_playwright
os.makedirs("tests/shots", exist_ok=True); bad = []
def ok(name, cond, extra=""):
    print(("PASS " if cond else "FAIL ") + name, str(extra)[:240], flush=True)
    if not cond: bad.append(name)
URL = "http://127.0.0.1:%s/" % os.environ.get("PORT", "8765")
SRC = "document.querySelector('#map img') && document.querySelector('#map img').src"
def idle(pg, s=1.0):
    time.sleep(.6); pg.wait_for_function("!document.documentElement.classList.contains('shiny-busy')", timeout=120000); time.sleep(s)
def drawn(pg, before):
    pg.wait_for_function("a => { var i = document.querySelector('#map img'); return i && i.src !== a && i.naturalWidth > 0; }", arg=before or "", timeout=120000); idle(pg)
def ratio(pg): return pg.evaluate("(function(){var i=document.querySelector('#map img');return i.naturalWidth/i.naturalHeight})()")
def tab(pg, t): pg.click(".side-tabs a[data-value=%s]" % t); time.sleep(.5)
def shot(pg, n): pg.screenshot(path="tests/shots/saved_%s.png" % n)
with sync_playwright() as p:
    exe = os.environ.get("CHROME"); b = p.chromium.launch(args=["--no-sandbox"], **({"executable_path": exe} if exe else {}))
    cx = b.new_context(viewport={"width": 1440, "height": 900}, accept_downloads=True); pg = cx.new_page(); errs = []; pg.on("pageerror", lambda e: errs.append(str(e)))
    pg.goto(URL); pg.wait_for_selector("#home_q", timeout=60000); time.sleep(2); pg.fill("#home_q", "Elkins"); pg.keyboard.press("Enter")
    pg.wait_for_selector(".fetch-card", timeout=60000); time.sleep(.5); shot(pg, "loading"); ok("a download says what it is getting", "Getting the streets of Elkins" in pg.inner_text(".fetch-card"))
    t = time.time(); tab(pg, "style"); pg.click("#style input[value=dusk]", force=True); tab(pg, "map"); ok("the page answers while a download runs", time.time() - t < 3, time.time() - t)
    pg.wait_for_function("document.querySelector('.fetch-card') && document.querySelector('.fetch-card').innerText.indexOf('second one') > 0", timeout=20000); ok("moving to a second server is said in words", True)
    pg.click("#fetch_cancel"); pg.wait_for_function("!document.querySelector('.fetch-card')", timeout=10000); time.sleep(8); ok("Cancel stops it and nothing is drawn", not pg.evaluate(SRC))
    pg.click("#draw"); pg.wait_for_selector(".fetch-card", timeout=20000); drawn(pg, ""); ok("Draw map tries again and draws", not pg.query_selector(".fetch-card"))
    s0 = pg.evaluate(SRC); pg.click("#view label:has(input[value=lights])"); pg.wait_for_selector(".fetch-card", timeout=20000); ok("the last map stays up during the next download", pg.evaluate(SRC) == s0)
    pg.wait_for_function("document.querySelector('#map').innerText.indexOf('did not answer') >= 0", timeout=60000); ok("a failed download gives its reason", True); shot(pg, "failed")
    pg.click("#view label:has(input[value=blocks])"); drawn(pg, "")
    a = pg.evaluate("[document.querySelector('.side-foot').getBoundingClientRect().right, document.querySelector('#save_map').getBoundingClientRect().right]"); ok("Save fits the panel", a[1] <= a[0] - 8, a)
    tab(pg, "style"); r = {}
    for f, tn in (("square", "upright"), ("page", "upright"), ("page", "sideways"), ("circle", "sideways")):
        s0 = pg.evaluate(SRC); pg.click("#frame input[value=%s]" % f, force=True); time.sleep(.2); pg.click("#turn input[value=%s]" % tn, force=True); drawn(pg, s0); idle(pg, 1.5); r[f + tn] = ratio(pg); shot(pg, f + "_" + tn)
    ok("upright sheets are tall and sideways sheets are wide", r["squareupright"] < 1 and r["pageupright"] < 1 and r["pagesideways"] > 1.2 and r["circlesideways"] > 1.2, r)
    ok("a shape needs no download", not pg.query_selector(".fetch-card"))
    s0 = pg.evaluate(SRC); pg.click("#frame input[value=square]", force=True); pg.click("#turn input[value=upright]", force=True); drawn(pg, s0); idle(pg, 2); ok("the figures follow the shape", "square" in pg.inner_text("#stats"), pg.inner_text("#stats")[:120])
    s0 = pg.evaluate(SRC); pg.fill("#poster_title", "Home <b>town</b>"); drawn(pg, s0); pg.click("#save_map"); pg.wait_for_function("document.body.innerText.indexOf('Saved to My maps') >= 0", timeout=60000)
    pg.click(".navbar a[data-value=maps]"); pg.wait_for_selector(".my-card", timeout=20000); time.sleep(1); shot(pg, "mymaps"); print("     cards", pg.evaluate("Array.from(document.querySelectorAll('.my-card .sample')).map(c => c.getAttribute('onclick').slice(30, 72))")); ok("one press saves one map", pg.evaluate("document.querySelectorAll('.my-card').length") == 1); ok("the saved map is listed as plain text", pg.inner_text(".my-card h2") == "Home <b>town</b>", pg.inner_text(".my-card"))
    pg.fill("#my_find", "nothing"); time.sleep(.3); ok("search hides what does not match", not pg.is_visible(".my-card") and pg.is_visible("#my_none")); pg.fill("#my_find", ""); time.sleep(.3)
    with pg.expect_download(timeout=30000) as d: pg.click(".my-acts button >> nth=0")
    f = "/tmp/sent.overmap"; d.value.save_as(f); ok("Send saves a small file", d.value.suggested_filename.endswith(".overmap") and os.path.getsize(f) < 1e6, (d.value.suggested_filename, os.path.getsize(f)))
    pg.click(".my-acts button >> nth=1"); pg.wait_for_selector("#my_remove_yes"); time.sleep(.5); pg.click("#my_remove_yes"); pg.wait_for_selector(".my-empty", timeout=20000); ok("Remove asks first, then removes", True)
    p2 = cx.new_page(); p2.on("pageerror", lambda e: errs.append(str(e))); p2.goto(URL); p2.wait_for_selector("#home_q"); time.sleep(2); p2.click(".navbar a[data-value=maps]"); time.sleep(1.5)
    open("/tmp/bad.overmap", "w").write('{"app":"Overmaps","settings":"<script>"}'); p2.set_input_files("#my_file_in", "/tmp/bad.overmap"); p2.wait_for_function("document.body.innerText.indexOf('not an Overmaps map file') >= 0", timeout=20000); ok("a damaged file is refused", True)
    p2.set_input_files("#my_file_in", f); p2.wait_for_selector("#map img", timeout=120000); idle(p2, 5); v = p2.evaluate("['view','frame','style'].map(function (n) { return document.querySelector('input[name=' + n + ']:checked').value; })")
    ok("a file from someone else opens as it was saved", v == ["blocks", "square", "dusk"] and p2.input_value("#poster_title") == "Home <b>town</b>", v); shot(p2, "opened")
    tab(p2, "export"); time.sleep(1); shot(p2, "export")
    with p2.expect_download(timeout=60000) as d: p2.click("#download_data")
    d.value.save_as("/tmp/x.gpkg"); ok("map data saves a GeoPackage", open("/tmp/x.gpkg", "rb").read(6) == b"SQLite", d.value.suggested_filename)
    p2.select_option("#data_format", "geojson"); time.sleep(.5)
    with p2.expect_download(timeout=60000) as d: p2.click("#download_data")
    d.value.save_as("/tmp/x.geojson"); j = json.load(open("/tmp/x.geojson")); ok("map data saves GeoJSON with its source", len(j["features"]) > 100 and "OpenStreetMap" in j["features"][0]["properties"]["source"], len(j["features"]))
    with p2.expect_download(timeout=180000) as d: p2.click("#report")
    d.value.save_as("/tmp/report.pdf"); ok("the place report is a PDF", open("/tmp/report.pdf", "rb").read(4) == b"%PDF", d.value.suggested_filename)
    with p2.expect_download(timeout=180000) as d: p2.click("#download")
    ok("the poster's name says its shape", "_square" in d.value.suggested_filename, d.value.suggested_filename)
    p2.set_viewport_size({"width": 390, "height": 844}); time.sleep(1.5); ok("the three buttons fit a phone", p2.evaluate("document.documentElement.scrollWidth <= innerWidth + 1 && document.querySelector('#save_map').getBoundingClientRect().right <= innerWidth")); shot(p2, "phone")
    p2.click("button.navbar-toggle"); time.sleep(.8); p2.click(".navbar a[data-value=maps]"); time.sleep(1.5); ok("My maps fits a phone", p2.evaluate("document.documentElement.scrollWidth <= innerWidth + 1")); shot(p2, "mymaps_phone")
    ok("no script errors", not errs, errs); b.close()
sys.exit(1 if bad else 0)
