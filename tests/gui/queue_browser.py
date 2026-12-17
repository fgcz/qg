"""User actions shared by the queue usage scenarios."""

import csv
import io
import json
from pathlib import Path

from playwright.sync_api import Page, expect


def choose(page: Page, label: str, value: str) -> None:
    page.get_by_role("combobox", name=label, exact=True).select_option(value)


def tab(page: Page, name: str) -> None:
    page.get_by_role("navigation", name="Views").get_by_role("button", name=name, exact=True).click()


def select_order(page: Page, container: int) -> None:
    grid = page.get_by_role("grid", name="Orders and projects")
    column_filter = grid.get_by_label("Filter Container ID", exact=True)
    column_filter.fill(str(container))
    column_filter.press("Enter")
    grid.get_by_role("checkbox", name=f"Select order {container}", exact=True).check()
    column_filter.fill("")
    column_filter.press("Enter")


def open_portal(page: Page, url: str, *containers: int, technology: str = "Proteomics") -> None:
    page.goto(url)
    choose(page, "Technology", technology)
    for container in containers:
        select_order(page, container)


def vanquish(page: Page, instrument: str = "ASTRAL_1", mode: str = "Plate") -> None:
    choose(page, "Queue type", mode)
    choose(page, "Sampler", "Vanquish")
    choose(page, "Instrument", instrument)


def download(page: Page, label: str) -> tuple[str, Path]:
    with page.expect_download() as result:
        page.get_by_role("link", name=label, exact=True).click()
    return result.value.suggested_filename, result.value.path()


def queue_csv(page: Page, container: int) -> tuple[str, list[dict[str, str]]]:
    tab(page, "Queue preview")
    target = page.get_by_role("combobox", name="Upload target", exact=True)
    target.select_option(str(container))
    page.get_by_role("button", name=f"Upload to order {container}", exact=True).click()
    expect(page.get_by_role("status").filter(has_text="Would create workunit")).to_contain_text(
        f"container {container}"
    )
    name, path = download(page, "Download queue file")
    return name, read_queue_csv(path)


def read_queue_csv(path: Path) -> list[dict[str, str]]:
    contents = path.read_text()
    if contents.startswith("Bracket Type="):
        contents = contents.partition("\n")[2]
    return list(csv.DictReader(io.StringIO(contents)))


def parameters(page: Page) -> dict:
    tab(page, "Parameters")
    _, path = download(page, "Download Parameters JSON")
    return json.loads(path.read_text())


def expect_included(page: Page, count: int) -> None:
    tab(page, "Edit samples")
    expect(page.get_by_text(f"{count} of {count} included", exact=True)).to_be_visible()


def expect_plate_and_timeline(page: Page) -> None:
    tab(page, "Visualizations")
    expect(page.locator('.chart[data-rendered="plate"]')).to_be_visible(timeout=15000)
    expect(page.get_by_text("Group ↔ plate position", exact=False)).to_be_visible()
    choose(page, "View", "Acquisition timeline")
    expect(page.locator('.chart[data-rendered="queue"]')).to_be_visible(timeout=15000)
    expect(page.get_by_text("Group ↔ queue position", exact=False)).to_be_visible()
