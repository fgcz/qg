"""GUI scenarios — running plate-registered samples as a Vial queue.

The checkbox (``queue_app.py`` ``plates_as_vials``) sits at the top of the
"✎ Edit Samples" tab and is shown only when the selected source holds
injection-plate samples. Ticking it passes the selection through
``BfabricSampleSelection.with_plate_samples_as_vials``, so Queue Type follows.
"""

from __future__ import annotations

import re

from playwright.sync_api import Locator, Page, expect
from pytest_bdd import given, parsers, scenarios, then, when

from tests.gui import _helpers as H

scenarios("features/plate_samples_as_vials.feature")

_LABEL = "Run plate samples as vials"


def _checkbox_label(page: Page) -> Locator:
    return page.locator("label", has_text=_LABEL)


@given("the queue app is open as an employee")
def _open_app(page: Page, queue_app_url: str) -> None:
    H.open_app(page, queue_app_url)


@when(parsers.parse('I set "{label}" to "{value}"'))
def _set_selector(page: Page, label: str, value: str) -> None:
    H.set_dropdown(page, label, value)


@when(parsers.parse("I select order {container_id:d}"))
def _select_order(page: Page, container_id: int) -> None:
    H.select_order(page, container_id)


@when("I run the plate samples as vials")
def _tick(page: Page) -> None:
    page.locator("label", has_text="✎ Edit Samples").first.click()
    label = _checkbox_label(page).first
    expect(label).to_be_visible(timeout=10_000)
    label.click()


@then(parsers.parse('the "{label}" picker offers "{value}"'))
def _option_present(page: Page, label: str, value: str) -> None:
    H.expect_dropdown_options(page, label, value)


@then(parsers.parse('the "{label}" picker does not offer "{value}"'))
def _option_absent(page: Page, label: str, value: str) -> None:
    H.expect_dropdown_missing_option(page, label, value)


@then(parsers.parse("the selection banner reports {n:d} samples"))
def _banner_reports_count(page: Page, n: int) -> None:
    expect(page.get_by_text(re.compile(rf"\(Vial\).*{n}\s+samples")).first).to_be_visible(timeout=15_000)


@then("the sample table has a plate position column")
def _plate_columns(page: Page) -> None:
    expect(page.locator("td[data-cell-id$='_grid_position']").first).to_be_attached(timeout=10_000)


@then("the sample table has no plate position column")
def _no_plate_columns(page: Page) -> None:
    expect(page.locator("td[data-cell-id$='_sample_name']").first).to_be_attached(timeout=10_000)
    expect(page.locator("td[data-cell-id$='_grid_position']")).to_have_count(0)


@then("running plate samples as vials is not offered")
def _not_offered(page: Page) -> None:
    page.locator("label", has_text="✎ Edit Samples").first.click()
    expect(page.locator("td[data-cell-id$='_sample_name']").first).to_be_attached(timeout=10_000)
    expect(_checkbox_label(page)).to_have_count(0)
