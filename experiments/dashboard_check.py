"""Exercise the optional Shiny app on the same loopback network as its R process."""
import csv
import os
import socket
import subprocess
import time
from pathlib import Path
from urllib.error import URLError
from urllib.request import urlopen

from playwright.sync_api import sync_playwright

OUT = Path(os.environ.get("STUDY_RESULTS", "build/study")).resolve()


def exercise(page, url):
    errors = []
    page.on("pageerror", lambda error: errors.append(str(error)))
    page.goto(url)
    page.wait_for_selector("#chart img")

    def ready():
        page.wait_for_function("""() => {
          const img = document.querySelector('#chart img');
          return img && img.complete && img.naturalWidth > 0 &&
            document.querySelector('#reading')?.textContent.trim() &&
            !document.querySelector('.shiny-busy,.recalculating,.shiny-output-error') &&
            document.documentElement.scrollWidth <= window.innerWidth + 1;
        }""", timeout=15000)

    ready()
    page.screenshot(path=OUT / "dashboard_desktop.png", full_page=True)
    for study in ["coverage", "survival", "shrinkage", "power"]:
        old = page.locator("#reading").inner_text()
        page.select_option("#study", study)
        page.wait_for_function("old => document.querySelector('#reading').innerText !== old", arg=old)
        ready()
        with page.expect_download() as event:
            page.locator("#download").click()
        with event.value.path().open() as f:
            rows = list(csv.DictReader(f))
        assert rows, study
        if study in ("coverage", "power"):
            assert {int(r["n"]) for r in rows} == {24}
        print("Shiny", study, len(rows), "exported rows")
    page.select_option("#size", "96")
    page.wait_for_function("() => document.querySelector('#reading').innerText.includes('96')")
    page.set_viewport_size({"width": 390, "height": 844})
    page.wait_for_function("() => document.querySelector('#chart img').clientWidth < 390")
    ready()
    page.screenshot(path=OUT / "dashboard_mobile.png", full_page=True)
    assert not errors, errors
    print("Shiny desktop, mobile, study selection and CSV downloads passed")


def main():
    with socket.socket() as sock:
        sock.bind(("127.0.0.1", 0))
        port = sock.getsockname()[1]
    url = f"http://127.0.0.1:{port}"
    OUT.mkdir(exist_ok=True, parents=True)
    server = subprocess.Popen(["Rscript", "-e", f"shiny::runApp('dashboard',host='127.0.0.1',"
                               f"port={port},launch.browser=FALSE)"],
                              env={**os.environ, "STATCRAFT_RESULTS": str(OUT)})
    try:
        for _ in range(100):
            if server.poll() is not None:
                raise RuntimeError("Shiny stopped before responding")
            try:
                with urlopen(url, timeout=3) as response:
                    assert response.status == 200
                break
            except URLError:
                time.sleep(.2)
        else:
            raise TimeoutError("Shiny startup timed out")
        with sync_playwright() as browser_api:
            browser = browser_api.chromium.launch()
            exercise(browser.new_page(viewport={"width": 1366, "height": 850}), url)
            browser.close()
    finally:
        if server.poll() is None:
            server.terminate()
            server.wait(timeout=10)


if __name__ == "__main__":
    main()
