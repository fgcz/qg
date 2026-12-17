"""Portal launch and sample-source usage scenarios from tests/gui/features."""

import re

import pytest
from playwright.sync_api import Page, expect

from tests.gui.queue_browser import choose, expect_included, open_portal, parameters, select_order, tab, vanquish

pytestmark = pytest.mark.bfabric
CHILD_ORDER = {"entity_id": 37170, "entity_class": "Order", "scenario": "scenario_child_samples"}
MIXED_NOTE = "This selection contains injection-plate samples and storage-box or loose samples."


@pytest.mark.parametrize(
    "portal_url",
    [{"entity_id": 37190, "entity_class": "Order"}],
    indirect=True,
)
def test_employee_launch_uses_the_orders_technology_and_preselects_it(page: Page, portal_url: str):
    page.goto(portal_url)
    expect(page.get_by_label("Technology", exact=True)).to_have_value("Metabolomics")
    expect(page.get_by_role("checkbox", name="Select order 37190", exact=True)).to_be_checked()
    expect(page.get_by_text("Selected · 37190", exact=True)).to_be_visible()


@pytest.mark.parametrize("portal_url", [{"entity_id": 37190, "is_employee": False}], indirect=True)
def test_pinned_launch_uses_the_orders_technology(page: Page, portal_url: str):
    page.goto(portal_url)
    expect(page.get_by_label("Technology", exact=True)).to_have_value("Metabolomics")
    expect(page.get_by_text("Container 37190", exact=True)).to_be_visible()


@pytest.mark.parametrize("portal_url", [{"entity_id": 37180, "is_employee": False}], indirect=True)
def test_pinned_user_has_no_employee_order_browser(page: Page, portal_url: str):
    page.goto(portal_url)
    expect(page.get_by_text("Container 37180", exact=True)).to_be_visible()
    expect(page.get_by_role("grid", name="Orders and projects")).to_have_count(0)
    expect(page.get_by_role("button", name="Refresh projects")).to_have_count(0)


@pytest.mark.parametrize("portal_url", [{"entity_id": 37180, "is_employee": False}], indirect=True)
def test_pinned_user_can_change_queue_settings(page: Page, portal_url: str):
    page.goto(portal_url)
    choose(page, "Technology", "Proteomics")
    choose(page, "Sampler", "Vanquish")
    choose(page, "Instrument", "ASTRAL_1")
    expect(page.get_by_label("Queue type", exact=True)).to_have_value("Plate")
    expect(page.get_by_role("grid", name="Formatted queue")).to_be_visible()


@pytest.mark.parametrize("portal_url", [{"entity_id": 99999, "is_employee": False}], indirect=True)
def test_empty_pinned_container_reports_no_samples(page: Page, portal_url: str):
    page.goto(portal_url)
    expect(page.get_by_role("alert")).to_have_text("No samples found in the launch container for this selection.")
    expect(page.get_by_role("link", name="Download queue file")).to_have_count(0)


def test_empty_order_reports_no_samples_to_employee(page: Page, portal_url: str):
    open_portal(page, portal_url, 99999)
    expect(page.get_by_role("status").filter(has_text="No samples found")).to_be_visible()
    expect(page.get_by_role("link", name="Download queue file")).to_have_count(0)


def test_employee_is_prompted_to_select_an_order(page: Page, portal_url: str):
    page.goto(portal_url)
    expect(page.get_by_text("Select an order and include at least one sample.", exact=True)).to_be_visible()
    expect(page.get_by_role("button", name=re.compile(r"^Upload to order |^Choose an upload target$"))).to_have_count(0)


def test_selected_orders_stay_at_the_top_through_sorting_and_filtering(page: Page, portal_url: str):
    page.goto(portal_url)
    choose(page, "Technology", "Proteomics")
    grid = page.get_by_role("grid", name="Orders and projects")
    table_body = grid
    checkboxes = table_body.get_by_role("checkbox", name=re.compile("^Select order "))
    first = table_body.get_by_role("checkbox", name="Select order 37181", exact=True)
    second = table_body.get_by_role("checkbox", name="Select order 37180", exact=True)

    first.press("Space")
    expect(checkboxes.first).to_have_attribute("aria-label", "Select order 37181")
    expect(first).to_be_focused()
    select_order(page, 37180)
    expect(first).to_be_checked()
    expect(second).to_be_checked()

    order_header = grid.get_by_role("columnheader", name=re.compile("^Container ID"))
    order_title = order_header.get_by_text("Container ID", exact=True)
    order_title.click()
    expect(order_header).to_have_attribute("aria-sort", "ascending")
    expect(checkboxes.first).to_have_attribute("aria-label", "Select order 37181")
    expect(checkboxes.nth(1)).to_have_attribute("aria-label", "Select order 37180")
    order_title.click()
    expect(order_header).to_have_attribute("aria-sort", "descending")
    expect(checkboxes.first).to_have_attribute("aria-label", "Select order 37181")
    expect(checkboxes.nth(1)).to_have_attribute("aria-label", "Select order 37180")

    column_filter = grid.get_by_label("Filter Container ID", exact=True)
    column_filter.press_sequentially("37180")
    expect(checkboxes).to_have_count(2)
    first.click()
    expect(first).to_have_count(0)
    expect(checkboxes).to_have_count(1)
    expect(second).to_be_checked()
    column_filter.press("ControlOrMeta+a")
    column_filter.press("Backspace")
    expect(first).not_to_be_checked()
    expect(checkboxes.first).to_have_attribute("aria-label", "Select order 37180")

    first.check()
    expect(table_body.get_by_role("checkbox", checked=True)).to_have_count(2)
    column_filter.press_sequentially("no matching order")
    expect(checkboxes).to_have_count(2)
    page.get_by_role("button", name="Clear selection", exact=True).click()
    expect(checkboxes).to_have_count(0)
    expect(page.get_by_text("Select an order and include at least one sample.", exact=True)).to_be_visible()
    column_filter.press("ControlOrMeta+a")
    column_filter.press("Backspace")
    expect(first).not_to_be_checked()
    expect(second).not_to_be_checked()


@pytest.mark.parametrize(
    "container, mode, unavailable, sampler, instrument",
    [(37180, "Plate", "Vial", "Vanquish", "ASTRAL_1"), (37182, "Vial", "Plate", "MClass", "LUMOS_2")],
)
def test_single_placement_controls_queue_type_and_available_hardware(
    page: Page, portal_url: str, container: int, mode: str, unavailable: str, sampler: str, instrument: str
):
    open_portal(page, portal_url, container)
    queue_type = page.get_by_label("Queue type", exact=True)
    expect(queue_type).to_have_value(mode)
    expect(queue_type.get_by_role("option", name=unavailable, exact=True)).to_have_count(0)
    if mode == "Plate":
        expect(page.get_by_label("Sampler", exact=True).get_by_role("option", name="MClass", exact=True)).to_have_count(
            0
        )
    choose(page, "Sampler", sampler)
    instruments = page.get_by_label("Instrument", exact=True)
    expect(instruments.get_by_role("option", name=instrument, exact=True)).to_have_count(1)
    if mode == "Plate":
        expect(instruments.get_by_role("option", name="LUMOS_2", exact=True)).to_have_count(0)


def test_plate_order_can_generate_a_vial_queue_and_restore_plate_placement(page: Page, portal_url: str):
    open_portal(page, portal_url, 37180)
    vanquish(page)
    page.get_by_label("Queue name", exact=True).fill("converted")
    expect_included(page, 12)
    samples = page.get_by_role("grid", name="Sample selection")
    queue_type = page.get_by_label("Queue type", exact=True)
    convert = page.get_by_role("checkbox", name="Run plate samples as vials", exact=True)
    expect(queue_type).to_have_value("Plate")
    expect(queue_type.get_by_role("option", name="Vial", exact=True)).to_have_count(0)
    expect(samples.get_by_label("Filter Well", exact=True)).to_be_visible()

    convert.check()
    expect(queue_type).to_have_value("Vial")
    expect(queue_type.get_by_role("option", name="Plate", exact=True)).to_have_count(0)
    expect_included(page, 12)
    expect(samples.get_by_label("Filter Well", exact=True)).to_have_count(0)
    expect(page.get_by_text("0 on injection plates · 0 in storage boxes · 12 loose", exact=False)).to_be_visible()
    expect(page.get_by_role("group", name=re.compile("^Plates · order"))).to_have_count(0)
    choose(page, "Starting well", "B2")

    saved = parameters(page)
    assert saved["parameters"]["queue_type"] == "Vial"
    assert saved["parameters"]["queue_name"] == "converted"
    assert saved["parameters"]["start_position"] == "B2"
    assert len(saved["queue"]["samples"]) == 12

    tab(page, "Edit samples")
    convert.uncheck()
    expect(queue_type).to_have_value("Plate")
    expect_included(page, 12)
    expect(samples.get_by_label("Filter Well", exact=True)).to_be_visible()


def test_vial_order_does_not_offer_plate_conversion(page: Page, portal_url: str):
    open_portal(page, portal_url, 37182)
    expect_included(page, 1)
    expect(page.get_by_role("checkbox", name="Run plate samples as vials", exact=True)).to_have_count(0)


@pytest.mark.parametrize("containers, technology", [((37183,), "Metabolomics"), ((37180, 37182), "Proteomics")])
def test_mixed_placement_offers_both_queue_types_defaulting_to_vial(
    page: Page, portal_url: str, containers: tuple[int, ...], technology: str
):
    open_portal(page, portal_url, *containers, technology=technology)
    mode = page.get_by_label("Queue type", exact=True)
    expect(mode.get_by_role("option", name="Plate", exact=True)).to_have_count(1)
    expect(mode.get_by_role("option", name="Vial", exact=True)).to_have_count(1)
    expect(mode).to_have_value("Vial")


def test_off_plate_samples_are_used_for_mixed_vial_order(page: Page, portal_url: str):
    open_portal(page, portal_url, 37183, technology="Metabolomics")
    choose(page, "Queue type", "Vial")
    expect_included(page, 4)
    samples = page.get_by_role("grid", name="Sample selection")
    for number in range(5, 9):
        expect(samples.get_by_role("checkbox", name=f"Include Mixed_{number:02d}", exact=True)).to_be_checked()


def test_switching_mixed_selection_to_plate_removes_vial_only_hardware(page: Page, portal_url: str):
    open_portal(page, portal_url, 37180, 37182)
    mode = page.get_by_label("Queue type", exact=True)
    expect(mode.get_by_role("option", name="Plate", exact=True)).to_have_count(1)
    sampler = page.get_by_label("Sampler", exact=True)
    expect(sampler.get_by_role("option", name="MClass", exact=True)).to_have_count(1)
    choose(page, "Queue type", "Plate")
    expect(sampler.get_by_role("option", name="MClass", exact=True)).to_have_count(0)
    choose(page, "Sampler", "Vanquish")
    instruments = page.get_by_label("Instrument", exact=True)
    expect(instruments.get_by_role("option", name="ASTRAL_1", exact=True)).to_have_count(1)
    expect(instruments.get_by_role("option", name="LUMOS_2", exact=True)).to_have_count(0)


@pytest.mark.parametrize("mode", ["Plate", "Vial"])
def test_plate_picker_follows_queue_type(page: Page, portal_url: str, mode: str):
    open_portal(page, portal_url, 37183, technology="Metabolomics")
    choose(page, "Queue type", mode)
    plates = page.get_by_role("group", name=re.compile("^Plates · order"))
    if mode == "Plate":
        expect(plates.get_by_role("checkbox", name="50003", exact=True)).to_be_visible()
    else:
        expect(plates).to_have_count(0)


@pytest.mark.parametrize(
    "container, technology", [(37183, "Metabolomics"), (37180, "Proteomics"), (37182, "Proteomics")]
)
def test_composition_note_is_specific_to_mixed_placement(page: Page, portal_url: str, container: int, technology: str):
    open_portal(page, portal_url, container, technology=technology)
    expect(page.get_by_role("grid", name="Formatted queue")).to_be_visible()
    expect(page.get_by_text(MIXED_NOTE, exact=True)).to_have_count(int(container == 37183))


@pytest.mark.parametrize("portal_url", [{"scenario": "scenario_project_support"}], indirect=True)
def test_project_without_order_items_derives_plate_mode_from_samples(page: Page, portal_url: str):
    open_portal(page, portal_url, 37210, technology="Metabolomics")
    mode = page.get_by_label("Queue type", exact=True)
    expect(mode).to_have_value("Plate")
    expect(mode.get_by_role("option", name="Vial", exact=True)).to_have_count(0)
    expect(page.get_by_text("No order items for 37210.", exact=False)).to_be_visible()


def test_project_without_order_items_derives_vial_mode_from_samples(page: Page, portal_url: str):
    open_portal(page, portal_url, 37196, technology="Metabolomics")
    mode = page.get_by_label("Queue type", exact=True)
    expect(mode).to_have_value("Vial")
    expect(mode.get_by_role("option", name="Plate", exact=True)).to_have_count(0)


def test_sample_source_switch_restores_all_container_samples(page: Page, portal_url: str):
    open_portal(page, portal_url, 37182)
    expect(page.get_by_label("Sample source", exact=True)).to_have_value("Order items")
    expect_included(page, 1)
    expect(page.get_by_text(re.compile(r"^1 × Unspecified ·"))).to_be_visible()
    choose(page, "Sample source", "All container samples")
    expect_included(page, 6)
    expect(page.get_by_text(re.compile(r"^6 × Unspecified ·"))).to_be_visible()


def test_switching_sample_source_preserves_plate_placement(page: Page, portal_url: str):
    open_portal(page, portal_url, 37180)
    expect(page.get_by_label("Queue type", exact=True)).to_have_value("Plate")
    choose(page, "Sample source", "All container samples")
    expect_included(page, 12)
    expect(page.get_by_label("Queue type", exact=True)).to_have_value("Plate")


@pytest.mark.parametrize("portal_url", [CHILD_ORDER], indirect=True)
def test_derived_plate_samples_are_available_in_order_items(page: Page, portal_url: str):
    page.goto(portal_url)
    choose(page, "Queue type", "Plate")
    expect_included(page, 2)
    expect(page.get_by_role("group", name=re.compile("^Plates · order"))).to_be_visible()
    expect(page.get_by_role("group", name="Sample generations")).to_be_visible()
    expect(
        page.get_by_text("2 on injection plates · 2 in storage boxes · 1 loose · 3 derived", exact=False)
    ).to_be_visible()


@pytest.mark.parametrize("portal_url", [CHILD_ORDER], indirect=True)
def test_deselecting_original_generation_narrows_vial_samples(page: Page, portal_url: str):
    page.goto(portal_url)
    choose(page, "Queue type", "Vial")
    expect_included(page, 3)
    page.get_by_role("checkbox", name="Original (2)", exact=True).uncheck()
    expect_included(page, 1)
    expect(
        page.get_by_text("2 on injection plates · 0 in storage boxes · 1 loose · 3 derived", exact=False)
    ).to_be_visible()


@pytest.mark.parametrize("portal_url", [CHILD_ORDER], indirect=True)
def test_all_container_samples_include_unordered_samples(page: Page, portal_url: str):
    page.goto(portal_url)
    choose(page, "Queue type", "Vial")
    expect_included(page, 3)
    choose(page, "Sample source", "All container samples")
    expect_included(page, 4)
    placement = page.get_by_text("2 on injection plates · 2 in storage boxes · 2 loose", exact=False)
    expect(placement).to_be_visible()
    expect(placement).not_to_contain_text("derived")


def test_project_fallback_notice_belongs_to_order_items_source(page: Page, portal_url: str):
    open_portal(page, portal_url, 37196, technology="Metabolomics")
    notice = page.get_by_text("No order items for 37196.", exact=False)
    expect(notice).to_be_visible()
    choose(page, "Sample source", "All container samples")
    expect(page.get_by_role("grid", name="Formatted queue")).to_be_visible()
    expect(notice).to_have_count(0)


def test_valid_combinations_table_is_accessible_before_selecting_an_order(page: Page, portal_url: str):
    page.goto(portal_url)
    tab(page, "Valid combinations")
    results = page.get_by_role("region", name="Queue results")
    expect(results.get_by_role("grid")).to_be_visible()
    expect(results.get_by_text(re.compile(r"\d+ of \d+ match the current settings"))).to_be_visible()


def test_checked_order_stays_under_headers_when_the_body_scrolls(page: Page, portal_url: str):
    page.set_viewport_size({"width": 1200, "height": 500})

    def extend_orders(route):
        response = route.fetch()
        orders = response.json()
        orders.extend(
            {**orders[0], "Container ID": 50000 + index, "Container Name": f"Synthetic order {index}"}
            for index in range(35)
        )
        route.fulfill(response=response, json=orders)

    page.route("**/api/orders", extend_orders)
    open_portal(page, portal_url, 37180)
    grid = page.get_by_role("grid", name="Orders and projects")
    selected = grid.get_by_role("checkbox", name="Select order 37180", exact=True)
    expect(selected).to_be_checked()
    body = grid.locator(".tabulator-tableholder")
    initial = selected.bounding_box()
    assert initial
    assert body.evaluate("body => { body.scrollTop = 600; return body.scrollTop }") > 200
    current = selected.bounding_box()
    assert current and abs(current["y"] - initial["y"]) <= 1
    assert current["y"] > grid.get_by_role("columnheader", name="Select").bounding_box()["y"]
    selected.click()
    expect(page.get_by_text("Selected · 37180", exact=True)).to_have_count(0)


def test_sample_read_error_has_one_retry_and_keeps_the_order(page: Page, portal_url: str):
    failures = 1

    def fail_one_read(route):
        nonlocal failures
        if failures:
            failures -= 1
            route.fulfill(status=500, json={"detail": "test read failure"})
        else:
            route.continue_()

    page.route("**/api/orders/samples", fail_one_read)
    open_portal(page, portal_url, 37180)
    expect(page.get_by_role("alert").filter(has_text="Could not load samples")).to_be_visible()
    expect(page.get_by_text("No samples found", exact=False)).to_have_count(0)
    page.get_by_role("button", name="Retry loading samples", exact=True).click()
    expect(page.get_by_role("grid", name="Formatted queue")).to_be_visible()
    expect(page.get_by_role("alert")).to_have_count(0)
    expect(page.get_by_role("checkbox", name="Select order 37180", exact=True)).to_be_checked()


def test_desktop_collapsed_order_input_shows_the_target_and_queue_rows(page: Page, portal_url: str):
    page.set_viewport_size({"width": 1366, "height": 768})
    open_portal(page, portal_url, 37180)
    vanquish(page)
    page.get_by_role("button", name="Collapse input", exact=True).click()
    page.evaluate("window.scrollTo(0, 0)")
    expect(page.get_by_role("button", name="Edit orders", exact=True)).to_be_in_viewport()
    expect(page.get_by_label("Upload target", exact=True)).to_be_in_viewport()
    table = page.get_by_role("grid", name="Formatted queue")
    expect(table.get_by_role("row").nth(5)).to_be_in_viewport(ratio=0.99)


def test_header_refresh_keeps_the_order_column_filter(page: Page, portal_url: str):
    page.set_viewport_size({"width": 1366, "height": 768})
    open_portal(page, portal_url, 37180)
    section = page.get_by_role("region", name="Sample input")
    expect(section.get_by_label("Find an order or project", exact=True)).to_have_count(0)
    refresh = section.get_by_role("button", name="Refresh projects", exact=True)
    jump = section.get_by_role("link", name="Jump to results", exact=True)
    expect(refresh).to_be_visible()
    assert refresh.bounding_box()["x"] > jump.bounding_box()["x"]

    grid = section.get_by_role("grid", name="Orders and projects")
    column_filter = grid.get_by_label("Filter Container ID", exact=True)
    column_filter.press_sequentially("37181")
    selected = grid.get_by_role("checkbox", name="Select order 37180", exact=True)
    match = grid.get_by_role("checkbox", name="Select order 37181", exact=True)
    expect(grid.get_by_role("checkbox")).to_have_count(2)
    rows = page.request.get(f"{portal_url}api/orders").json()
    page.route("**/api/orders/refresh", lambda route: route.fulfill(status=500, json={"detail": "Test refresh error"}))
    refresh.click()
    expect(section.get_by_role("alert")).to_contain_text("Use Refresh projects to try again")

    page.unroute("**/api/orders/refresh")
    page.route("**/api/orders/refresh", lambda route: route.fulfill(json=rows))
    refresh.click()
    expect(section.get_by_role("alert")).to_have_count(0)
    expect(column_filter).to_have_value("37181")
    expect(grid.get_by_role("checkbox")).to_have_count(2)
    expect(selected).to_be_checked()
    expect(match).not_to_be_checked()
