"""Queue settings and validation scenarios from the portal usage guide."""

import re

import pytest
from playwright.sync_api import Page, expect

from tests.gui.queue_browser import choose, expect_plate_and_timeline, open_portal, select_order, vanquish

pytestmark = pytest.mark.bfabric


@pytest.mark.parametrize(
    "container, technology, negative",
    [(37180, "Proteomics", False), (37195, "Metabolomics", True)],
)
def test_technology_defaults_select_the_matching_polarities_and_methods(
    page: Page, portal_url: str, container: int, technology: str, negative: bool
):
    open_portal(page, portal_url, container, technology=technology)
    expect(page.get_by_role("checkbox", name="Positive", exact=True)).to_be_checked()
    expect(page.get_by_label("Method (pos)", exact=True)).to_be_enabled()
    expect(page.get_by_role("checkbox", name="Negative", exact=True)).to_be_checked(checked=negative)
    expect(page.get_by_label("Method (neg)", exact=True)).to_have_count(int(negative))


def test_deselecting_negative_polarity_hides_its_method(page: Page, portal_url: str):
    open_portal(page, portal_url, 37195, technology="Metabolomics")
    method = page.get_by_label("Method (neg)", exact=True)
    expect(method).to_be_enabled()
    page.get_by_role("checkbox", name="Negative", exact=True).uncheck()
    expect(method).to_have_count(0)
    expect(page.get_by_label("Method (pos)", exact=True)).to_be_enabled()


@pytest.mark.parametrize("container, mode", [(37195, "Plate"), (37196, "Vial")])
def test_metabolomics_can_run_without_a_qc_layout(page: Page, portal_url: str, container: int, mode: str):
    open_portal(page, portal_url, container, technology="Metabolomics")
    vanquish(page, "EXPLORIS_3", mode)
    choose(page, "QC layout", "no_layout")
    expect(page.get_by_label("QC layout", exact=True)).to_have_value("no_layout")
    expect(page.get_by_label("Pattern", exact=True)).to_have_count(0)
    expect(page.get_by_role("grid", name="Formatted queue")).to_be_visible()


def test_proteomics_requires_a_qc_layout(page: Page, portal_url: str):
    open_portal(page, portal_url, 37180)
    vanquish(page)
    qc = page.get_by_label("QC layout", exact=True)
    expect(qc).to_have_value("standard")
    expect(qc.get_by_role("option", name="no_layout", exact=True)).to_have_count(0)


@pytest.mark.parametrize("portal_url", [{"entity_id": 37195, "is_employee": False}], indirect=True)
def test_calibration_layout_provides_a_value_and_unit_for_each_level(page: Page, portal_url: str):
    page.goto(portal_url)
    choose(page, "Technology", "Metabolomics")
    vanquish(page, "EXPLORIS_3")
    choose(page, "QC layout", "cal_series")
    concentrations = page.get_by_role("group", name="Standard concentrations")
    expect(concentrations.get_by_role("spinbutton")).to_have_count(7)
    for level in range(1, 8):
        expect(concentrations.get_by_label(f"Level {level}", exact=True)).to_be_editable()
        expect(concentrations.get_by_label(f"Unit for level {level}", exact=True)).to_be_enabled()


@pytest.mark.parametrize("portal_url", [{"entity_id": 37195, "is_employee": False}], indirect=True)
def test_switching_to_standard_qc_hides_calibration_controls(page: Page, portal_url: str):
    page.goto(portal_url)
    choose(page, "Technology", "Metabolomics")
    vanquish(page, "EXPLORIS_3")
    choose(page, "QC layout", "cal_series")
    concentrations = page.get_by_role("group", name="Standard concentrations")
    expect(concentrations).to_be_visible()
    choose(page, "QC layout", "standard")
    expect(concentrations).to_have_count(0)


@pytest.mark.parametrize("container, mode, wells", [(37180, "Plate", 0), (37182, "Vial", 1)])
def test_only_vial_mode_asks_for_a_starting_well(page: Page, portal_url: str, container: int, mode: str, wells: int):
    open_portal(page, portal_url, container)
    vanquish(page, mode=mode)
    expect(page.get_by_label("Starting tray", exact=True)).to_be_enabled()
    expect(page.get_by_label("Starting well", exact=True)).to_have_count(wells)


def test_one_plate_fits_and_generates_a_queue(page: Page, portal_url: str):
    open_portal(page, portal_url, 37180)
    vanquish(page)
    expect(page.get_by_role("grid", name="Formatted queue")).to_be_visible()
    expect(page.get_by_role("alert").filter(has_text="Not enough trays")).to_have_count(0)


def test_too_many_plates_reports_the_generation_error(page: Page, portal_url: str):
    open_portal(page, portal_url, 37200)
    vanquish(page)
    expect(page.get_by_role("alert").filter(has_text="Not enough trays (4) for 5 plates")).to_be_visible()
    sample_tab = page.get_by_role("navigation", name="Views").get_by_role("button", name="Edit samples", exact=True)
    expect(sample_tab).to_have_attribute("aria-current", "false")
    expect(page.get_by_role("button", name="Choose fewer plates")).to_be_visible()
    expect(page.get_by_role("button", name=re.compile(r"^Upload to order |^Choose an upload target$"))).to_have_count(0)
    expect(page.get_by_role("link", name="Download queue file")).to_have_count(0)


def test_capacity_error_keeps_the_visualization_open(page: Page, portal_url: str):
    open_portal(page, portal_url, 37180)
    vanquish(page)
    expect_plate_and_timeline(page)

    select_order(page, 37200)
    expect(page.get_by_role("alert").filter(has_text="Not enough trays")).to_be_visible()
    visualizations = page.get_by_role("navigation", name="Views").get_by_role(
        "button", name="Visualizations", exact=True
    )
    expect(visualizations).to_have_attribute("aria-current", "page")

    page.get_by_role("checkbox", name="Select order 37200", exact=True).uncheck()
    expect(page.locator('.chart[data-rendered="queue"]')).to_be_visible(timeout=15000)
    expect(page.get_by_role("alert")).to_have_count(0)


def test_qc_positions_show_visit_counts_after_generation(page: Page, portal_url: str):
    open_portal(page, portal_url, 37180)
    vanquish(page)
    expect(page.get_by_role("grid", name="Formatted queue")).to_be_visible()
    page.get_by_text("QC positions", exact=True).click()
    qc = page.get_by_role("complementary").get_by_role("grid")
    expect(qc.get_by_role("columnheader").filter(has_text="Visits")).to_be_visible()
    expect(
        qc.locator('[tabulator-field="visits"][role="gridcell"]').filter(has_text=re.compile(r"^[1-9]\d*$")).first
    ).to_be_visible()


def test_portal_visualizes_a_generated_plate_and_timeline(page: Page, portal_url: str):
    open_portal(page, portal_url, 37180)
    vanquish(page)
    expect_plate_and_timeline(page)
