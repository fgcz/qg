"""Capture the configuration editor's overview and editing views."""

import argparse
from pathlib import Path

from playwright.sync_api import expect, sync_playwright

TABS = {
    "Overview": "overview",
    "Queue Patterns": "queue_patterns",
    "Samples": "samples",
    "QC Layouts Well": "qc_layouts_well",
    "Instrument Config": "instrument_config",
    "Methods": "methods",
    "All Combinations": "all_combinations",
}


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--url", default="http://127.0.0.1:2720/")
    parser.add_argument("--output-dir", type=Path, default=Path(__file__).resolve().parent)
    args = parser.parse_args()
    args.output_dir.mkdir(parents=True, exist_ok=True)

    with sync_playwright() as playwright:
        browser = playwright.chromium.launch()
        page = browser.new_page(viewport={"width": 1500, "height": 1000})
        page.goto(args.url)
        for label, slug in TABS.items():
            page.get_by_role("button", name=label, exact=True).click()
            expect(page.get_by_role("group", name=label, exact=True)).to_be_visible()
            if label == "Queue Patterns":
                editor = page.get_by_role("textbox", name="Queue patterns TOML")
                expect(editor.locator(".tok-propertyName").first).to_be_visible()
            else:
                expect(page.locator(".tabulator-row").first).to_be_visible()
            page.screenshot(path=args.output_dir / f"editor_{slug}.png", full_page=True)
        browser.close()


if __name__ == "__main__":
    main()
