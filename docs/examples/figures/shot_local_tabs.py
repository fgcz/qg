"""Capture the queue app's preview, Parameters and sample-editing views."""

import argparse
from pathlib import Path

from playwright.sync_api import expect, sync_playwright


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--url", default="http://127.0.0.1:2721/")
    parser.add_argument("--output-dir", type=Path, default=Path(__file__).resolve().parent)
    args = parser.parse_args()
    args.output_dir.mkdir(parents=True, exist_ok=True)

    with sync_playwright() as playwright:
        browser = playwright.chromium.launch()
        page = browser.new_page(viewport={"width": 1600, "height": 1050})
        page.goto(args.url)
        page.get_by_label("Bundled sample tables").select_option("multi_project")
        page.get_by_label("Technology").select_option("Proteomics")
        page.get_by_label("Sampler").select_option("Vanquish")
        page.get_by_label("Instrument").select_option("ASTRAL_1")
        expect(page.get_by_role("link", name="Download queue file")).to_be_visible()
        page.screenshot(path=args.output_dir / "qg_gui_41786_queue_preview.png", full_page=True)

        page.get_by_role("button", name="Parameters", exact=True).click()
        expect(page.get_by_role("textbox", name="Parameters JSON")).to_be_visible()
        page.screenshot(path=args.output_dir / "qg_gui_41786_parameters.png", full_page=True)

        page.get_by_role("button", name="Edit samples", exact=True).click()
        page.screenshot(path=args.output_dir / "qg_gui_41786_sample_selection.png", full_page=True)
        page.get_by_role("button", name="Sample editor", exact=True).click()
        page.locator("qg-sample-table .grid-host").screenshot(path=args.output_dir / "qg_gui_41786_sample_editor.png")
        browser.close()


if __name__ == "__main__":
    main()
