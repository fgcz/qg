#!/usr/bin/env python3
"""Capture the standalone app's lipidomics and multi-container visualizations."""

import argparse
import socket
import subprocess
import sys
import time
from pathlib import Path
from urllib.error import URLError
from urllib.request import urlopen

from playwright.sync_api import Page, expect, sync_playwright

HERE = Path(__file__).resolve().parent


def _port() -> int:
    with socket.socket() as listener:
        listener.bind(("127.0.0.1", 0))
        return listener.getsockname()[1]


def _wait_for(url: str) -> None:
    deadline = time.monotonic() + 15
    while time.monotonic() < deadline:
        try:
            with urlopen(url, timeout=1) as response:
                if response.status == 200:
                    return
        except (URLError, TimeoutError):
            time.sleep(0.1)
    raise RuntimeError(f"Local app did not start at {url}.")


def _capture_plot(page: Page, path: Path, position: str) -> None:
    expect(page.get_by_text(f"Group ↔ {position} position", exact=False)).to_be_visible()
    page.locator(f'.chart[data-rendered="{position}"] .main-svg').first.screenshot(path=path)
    print(f"Wrote {path.name}")


def _capture(url: str, output: Path) -> None:
    with sync_playwright() as playwright:
        browser = playwright.chromium.launch()
        page = browser.new_page(viewport={"width": 1600, "height": 1100}, device_scale_factor=3)
        page.goto(url)
        page.get_by_label("Bundled saved runs").select_option("lipidomics_standard")
        page.get_by_role("button", name="Visualizations").click()
        page.get_by_label("View", exact=True).select_option("Acquisition timeline")
        _capture_plot(page, output / "fig_lipidomics_queue.png", "queue")

        page.goto(url)
        page.get_by_label("Bundled sample tables").select_option("multi_project")
        page.get_by_label("Technology").select_option("Proteomics")
        page.get_by_label("Sampler").select_option("Vanquish")
        page.get_by_label("Instrument").select_option("ASTRAL_1")
        page.get_by_role("button", name="Visualizations").click()
        page.get_by_label("Color by").select_option("Group")
        _capture_plot(page, output / "qg_gui_41786_visualizations_plate_layout_group.png", "plate")
        page.get_by_label("View", exact=True).select_option("Acquisition timeline")
        _capture_plot(page, output / "qg_gui_41786_visualizations_acquisition_timeline.png", "queue")
        browser.close()


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output-dir", type=Path, default=HERE)
    output = parser.parse_args().output_dir
    output.mkdir(parents=True, exist_ok=True)
    port = _port()
    url = f"http://127.0.0.1:{port}/"
    with subprocess.Popen(
        [sys.executable, "-m", "qg.apps.launcher_local", "--port", str(port), "--no-browser"]
    ) as process:
        try:
            _wait_for(url)
            _capture(url, output)
        finally:
            process.terminate()


if __name__ == "__main__":
    main()
