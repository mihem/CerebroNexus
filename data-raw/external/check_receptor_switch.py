"""Validate a running Slide-tags demo. Arguments: output directory, local port."""
import csv
import sys
from pathlib import Path
from playwright.sync_api import sync_playwright

out = Path(sys.argv[1])
out.mkdir(exist_ok=True, parents=True)
reference = out.parent / "reference"
with sync_playwright() as pw:
    browser = pw.chromium.launch(channel="chrome", headless=True)
    page = browser.new_page(viewport={"width": 1580, "height": 1000})
    page.goto(f"http://127.0.0.1:{int(sys.argv[2])}/?dataset=Slide-tags+melanoma+%28RNA%2C+spatial+and+TCR%29&page=linked_views")
    page.locator(".cv-library-chip").filter(has_text="CASRASNEQFF").first.click()
    page.wait_for_function("document.body.innerText.includes('83 / 2,535')")
    picker = page.locator("#cv_receptor_mode")
    picker.select_option("2")
    page.get_by_text("358 receptor-bearing", exact=False).first.wait_for()
    page.locator("#cv-config-open").click()
    with page.expect_download() as downloaded:
        page.locator("#cv-config-download").click()
    downloaded.value.save_as(out / "pair.json")
    page.keyboard.press("Escape")
    picker.select_option("1")
    page.get_by_text("761 receptor-bearing", exact=False).first.wait_for()
    page.locator("#cv-config-open").click()
    page.locator("#coordviews_config_upload").set_input_files(out / "pair.json")
    page.locator("#cv-config-status").filter(has_text="Restored 83").wait_for()
    page.keyboard.press("Escape")
    page.get_by_text("358 receptor-bearing", exact=False).first.wait_for()
    assert picker.input_value() == "2"
    page.screenshot(path=out / "switched.png")
    page.locator("a[data-value=immune_repertoire]").click()
    page.locator('#ir_tabs a[data-value="Assignments"]').click()
    page.locator("#ir_explicit_table tbody tr").first.filter(has_text="CASRASNEQFF").wait_for()
    page.screenshot(path=out / "repertoire.png")
    with page.expect_download() as downloaded:
        page.locator("#ir_explicit_download").click()
    downloaded.value.save_as(out / "members.csv")
    browser.close()

with (out / "members.csv").open(encoding="utf-8-sig", newline="") as stream:
    rows = list(csv.DictReader(stream))
beta = set((reference / "beta.txt").read_text().splitlines())
paired = set((reference / "paired.txt").read_text().splitlines())
assert len(rows) == 2535
assert {r["cell_barcode"] for r in rows if r["selected"] == "TRUE"} == beta
gid = next(r["group"] for r in rows if r["cell_barcode"] in paired)
assert {r["cell_barcode"] for r in rows if r["group"] == gid} == paired
assert all(r["eligible"] == "358" for r in rows)
print("Verified portable selection, receptor definition and cell assignments.")
