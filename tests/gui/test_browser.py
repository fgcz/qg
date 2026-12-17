"""Browser coverage for the three public GUI entry points."""

import json
import re
from pathlib import Path

import pytest
from playwright.sync_api import Page, expect

from tests.gui.queue_browser import choose, expect_plate_and_timeline, open_portal, vanquish

FIXTURES = Path(__file__).with_name("fixtures")


def test_edit_samples_and_download_a_local_queue(page: Page, local_url: str):
    page.goto(local_url)
    page.get_by_label("Bundled sample tables").select_option("vial_5x5")
    page.get_by_label("Technology").select_option("Proteomics")
    page.get_by_label("Sampler").select_option("Vanquish")
    page.get_by_label("Instrument").select_option("ASTRAL_1")
    expect(page.get_by_label("Plate layout", exact=True)).to_have_value("Vanquish_54")
    expect(page.get_by_label("QC layout", exact=True)).to_have_value("standard")
    page.get_by_role("button", name="Edit samples").click()
    sample = page.get_by_role("checkbox", name=re.compile(r"^Include (?!all samples)")).first
    sample.uncheck()
    page.get_by_role("button", name="Sample editor").click()
    row = page.get_by_role("grid", name="Editable samples").locator(".tabulator-row").nth(1)
    reordered = row.locator('[tabulator-field="sample_name"]').inner_text()
    row.locator('[tabulator-field="order"]').click()
    order = page.get_by_role("spinbutton", name="Edit Order")
    order.fill("0")
    order.press("Enter")
    page.get_by_label("Append sample name suffix").select_option("enriched")
    page.get_by_role("button", name="Queue preview").click()

    with page.expect_download() as output:
        page.get_by_role("link", name="Download queue file").click()
    assert output.value.suggested_filename.endswith("_ASTRAL_1_40000.csv")
    assert "_enriched" in output.value.path().read_text()

    page.get_by_role("button", name="Parameters", exact=True).click()
    with page.expect_download() as output:
        page.get_by_role("link", name="Download Parameters JSON").click()
    params = json.loads(output.value.path().read_text())
    samples = params["queue"]["samples"]
    assert len(samples) == 24
    assert samples[0]["sample_name"] == f"{reordered}_enriched"
    assert all(row["sample_name"].endswith("_enriched") for row in samples)


def test_replay_renders_both_plots_and_keeps_saved_parameters(page: Page, local_url: str):
    page.goto(local_url)
    page.get_by_role("button", name="Saved run", exact=True).click()
    page.get_by_label("Bundled saved runs").select_option("repro_proteomics_12")
    expect(page.get_by_role("heading", name="Reproducing a saved run")).to_be_visible()
    page.get_by_role("button", name="Visualizations").click()
    expect(page.locator(".chart .js-plotly-plot, .chart.js-plotly-plot")).to_be_visible(timeout=15000)
    page.get_by_label("View", exact=True).select_option("Acquisition timeline")
    page.get_by_label("Color by").select_option("QC cadence")
    expect(page.get_by_text("Group ↔ queue position", exact=False)).to_be_visible()
    page.get_by_role("button", name="Parameters", exact=True).click()
    expect(page.get_by_text('"seed": 1883415883', exact=False)).to_be_visible()


@pytest.mark.parametrize("app_fixture", ["local_url", pytest.param("portal_url", marks=pytest.mark.bfabric)])
def test_randomization_preserves_the_active_visualization(page: Page, request: pytest.FixtureRequest, app_fixture: str):
    app_url = request.getfixturevalue(app_fixture)
    if app_fixture == "portal_url":
        open_portal(page, app_url, 37180)
    else:
        page.goto(app_url)
        choose(page, "Bundled sample tables", "plate_5x5")
        choose(page, "Technology", "Proteomics")
    vanquish(page)
    expect_plate_and_timeline(page)
    choose(page, "Color by", "QC cadence")
    expect(page.locator('.chart[data-rendered="queue"]')).to_be_visible(timeout=15000)

    with page.expect_response(
        lambda response: response.url.endswith("/api/queue/runs") and response.request.method == "POST"
    ) as regenerated:
        choose(page, "Randomization", "random")

    assert regenerated.value.ok
    assert regenerated.value.json()["parameters"]["randomization"] == "random"
    visualizations = page.get_by_role("navigation", name="Views").get_by_role(
        "button", name="Visualizations", exact=True
    )
    expect(visualizations).to_have_attribute("aria-current", "page")
    expect(page.get_by_role("combobox", name="View", exact=True)).to_have_value("Acquisition timeline")
    expect(page.get_by_role("combobox", name="Color by", exact=True)).to_have_value("QC cadence")
    expect(page.locator('.chart[data-rendered="queue"]')).to_be_visible(timeout=15000)


@pytest.mark.bfabric
def test_portal_generates_uploads_and_downloads_the_golden_queue(page: Page, portal_url: str):
    page.goto(portal_url)
    page.get_by_label("Technology").select_option("Proteomics")
    page.get_by_label("Select order 37180", exact=True).check()
    page.get_by_label("Sampler").select_option("Vanquish")
    page.get_by_label("Instrument").select_option("ASTRAL_1")
    page.get_by_label("Date", exact=True).fill("2026-05-20")
    page.get_by_label("Queue name").fill("goldenref")

    expect(page.get_by_role("button", name="Download queue file")).to_be_disabled()
    page.get_by_role("button", name="Upload to order 37180").click()
    expect(page.get_by_text("Would create workunit in container 37180", exact=False)).to_be_visible()
    with page.expect_download() as output:
        page.get_by_role("link", name="Download queue file").click()
    assert output.value.path().read_bytes() == (FIXTURES / "expected" / "proteomics_astral1_37180.csv").read_bytes()


def test_editor_preview_preserves_tab_edits_and_validates_toml(page: Page, preview_url: str):
    page.goto(preview_url)
    page.get_by_role("button", name="Queue Patterns").click()
    field = page.get_by_role("textbox", name="Queue patterns TOML")
    expect(field).to_contain_text("# Queue Patterns")
    field.fill("[invalid toml")
    page.get_by_role("button", name="Samples", exact=True).click()
    expect(page.get_by_role("button", name="Add row")).to_be_visible()
    page.get_by_role("button", name="Queue Patterns").click()
    expect(field).to_have_text("[invalid toml")
    page.get_by_role("button", name="Validate", exact=True).click()
    expect(page.get_by_role("alert")).to_contain_text("configuration issue")
    expect(page.get_by_role("button", name="Save all")).to_have_count(0)
    page.once("dialog", lambda dialog: dialog.accept())
    page.get_by_role("button", name="Reload original").click()
    expect(field).to_contain_text("# Queue Patterns")
    page.get_by_role("button", name="Validate", exact=True).click()
    expect(page.get_by_text("Configuration is valid.", exact=True)).to_be_visible()


def test_toml_editors_highlight_config_and_support_undo(page: Page, preview_url: str):
    page.goto(preview_url)
    page.get_by_role("button", name="Queue Patterns", exact=True).click()
    field = page.get_by_role("textbox", name="Queue patterns TOML")
    expect(field.locator(".tok-comment").first).to_be_visible()
    expect(field.locator(".tok-atom").first).to_be_visible()
    expect(field.locator(".tok-propertyName").first).to_be_visible()
    expect(field.locator(".tok-string").first).to_be_visible()
    expect(field.locator(".tok-number").first).to_be_visible()

    field.fill("# Updated draft")
    expect(field).to_have_text("# Updated draft")
    field.press("ControlOrMeta+z")
    expect(field).to_contain_text("# Queue Patterns")

    editors = {
        "Tech Area Defaults": ["Technology defaults TOML"],
        "Formatting": ["Output formats TOML"],
        "Position": ["Samplers TOML", "Plate layouts TOML"],
    }
    for section, names in editors.items():
        page.get_by_role("button", name=section, exact=True).click()
        for name in names:
            field = page.get_by_role("textbox", name=name)
            field.scroll_into_view_if_needed()
            field.press("PageDown")
            expect(field.locator(".tok-propertyName").first).to_be_visible()
    expect(page.locator(".cm-lineNumbers:visible")).to_have_count(2)


def test_late_generation_response_does_not_replace_the_current_draft(page: Page, local_url: str):
    page.goto(local_url)
    page.get_by_label("Bundled sample tables").select_option("vial_5x5")
    expect(page.get_by_role("link", name="Download queue file")).to_be_visible()

    pending = []

    def hold_old_run(route):
        body = route.request.post_data_json
        if body["queue_name"] == "older":
            pending.append((route, route.fetch()))
        else:
            route.continue_()

    page.route("**/api/queue/runs", hold_old_run)
    field = page.get_by_label("Queue name", exact=True)
    with page.expect_request(lambda request: request.url.endswith("/api/queue/runs")):
        field.fill("older")
    field.fill("newer")
    page.get_by_role("button", name="Parameters", exact=True).click()
    viewer = page.get_by_role("textbox", name="Parameters JSON")
    expect(viewer).to_contain_text('"queue_name": "newer"')
    route, response = pending.pop()
    route.fulfill(response=response)
    expect(viewer).to_contain_text('"queue_name": "newer"')


def test_editor_grid_edits_filters_and_preserves_draft_at_small_width(page: Page, preview_url: str):
    page.set_viewport_size({"width": 1024, "height": 768})
    page.goto(preview_url)
    page.get_by_role("button", name="Samples", exact=True).click()
    grid = page.get_by_role("grid", name="Sample types")
    expect(grid).to_be_visible()
    expect(grid.locator(".tabulator-row input")).to_have_count(0)
    expect(page.get_by_role("button", name="Add row")).to_be_in_viewport()
    assert page.evaluate("document.documentElement.scrollWidth <= window.innerWidth")

    grid.get_by_label("Filter Sample ID", exact=True).press_sequentially("QC01")
    expect(grid.get_by_text("autoQC02", exact=True)).to_have_count(0)
    row = grid.locator(".tabulator-row").filter(has_text="autoQC01").first
    row.locator('[tabulator-field="sample_name"]').focus()
    field = page.get_by_role("textbox", name="Edit Sample name")
    field.fill("editedQC01")
    field.press("Enter")
    expect(row.get_by_text("editedQC01", exact=True)).to_be_visible()

    page.get_by_role("button", name="Methods", exact=True).click()
    expect(page.get_by_role("grid", name="Acquisition methods")).to_be_visible()
    page.get_by_role("button", name="Samples", exact=True).click()
    expect(grid.get_by_text("editedQC01", exact=True)).to_be_visible()

    page.get_by_role("button", name="Add row").click()
    new_field = page.get_by_role("textbox", name="Edit Technology")
    expect(new_field).to_be_focused()
    new_field.fill("Temp")
    new_field.press("Enter")
    grid.locator(".tabulator-row").filter(has_text="Temp").get_by_role("button", name="Delete row").click()
    expect(grid.get_by_text("Temp", exact=True)).to_have_count(0)

    page.get_by_role("button", name="Validate", exact=True).click()
    expect(page.get_by_text("Configuration is valid.", exact=True)).to_be_visible()


def test_editor_tabs_only_show_headings_for_distinct_sections(page: Page, preview_url: str):
    page.goto(preview_url)
    for name in (
        "Samples",
        "Queue Patterns",
        "QC Layouts Well",
        "QC Layouts Tip",
        "Instrument Config",
        "Tech Area Defaults",
        "Methods",
        "All Combinations",
    ):
        page.get_by_role("button", name=name, exact=True).click()
        panel = page.get_by_role("group", name=name, exact=True)
        expect(panel).to_be_visible()
        expect(panel.get_by_role("heading")).to_have_count(0)

    headings = {
        "Formatting": ["Instrument files and paths", "Output formats"],
        "Position": ["Sampler and plate layouts", "Samplers", "Plate layouts"],
        "Overview": ["Sampler", "Queue pattern", "QC positions", "Methods"],
    }
    for name, titles in headings.items():
        page.get_by_role("button", name=name, exact=True).click()
        panel = page.get_by_role("group", name=name, exact=True)
        expect(panel.get_by_role("heading")).to_have_text(titles)


def test_editor_categorical_filters_combine_and_clear(page: Page, preview_url: str):
    page.goto(preview_url)
    page.get_by_role("button", name="Samples", exact=True).click()
    grid = page.get_by_role("grid", name="Sample types")
    technology = grid.get_by_role("combobox", name="Filter Technology")
    sample_type = grid.get_by_role("combobox", name="Filter Sample type")

    technology.focus()
    expect(technology.get_by_role("option")).to_have_text(
        ["All", "Lipidomics", "Metabolomics", "Proteomics", "Testing"]
    )
    technology.select_option("Proteomics")
    expect(grid.get_by_role("gridcell", name="autoQC01", exact=True)).to_be_visible()
    expect(grid.get_by_role("gridcell", name="Metabolomics", exact=True)).to_have_count(0)

    sample_type.focus()
    sample_type.select_option("QC")
    expect(grid.get_by_role("gridcell", name="autoQC01", exact=True)).to_be_visible()
    expect(grid.get_by_role("gridcell", name="Metabolomics", exact=True)).to_have_count(0)
    expect(grid.get_by_role("gridcell", name="Blank", exact=True)).to_have_count(0)

    technology.focus()
    technology.select_option(label="All")
    expect(grid.get_by_role("gridcell", name="Metabolomics", exact=True).first).to_be_visible()
    expect(grid.get_by_role("gridcell", name="Blank", exact=True)).to_have_count(0)
    sample_type.focus()
    sample_type.select_option(label="All")
    expect(grid.get_by_role("gridcell", name="Blank", exact=True).first).to_be_visible()


def test_editor_prerequisites_and_draft_sample_references(page: Page, preview_url: str):
    page.goto(preview_url)
    page.get_by_text("Editing order", exact=True).click()
    guide = page.locator(".editor-order")
    guide.get_by_role("button", name="Open QC Layouts Well", exact=True).click()
    well = page.get_by_role("group", name="QC Layouts Well", exact=True)
    well.get_by_role("group", name="Prerequisites").get_by_role("button", name="Open Samples", exact=True).click()
    samples = page.get_by_role("grid", name="Sample types")
    sample = samples.get_by_role("row").filter(has_text="autoQC01")
    sample.get_by_role("gridcell", name="QC01", exact=True).dblclick()
    name = samples.get_by_role("textbox", name="Edit Sample ID")
    name.fill("DraftQC")
    name.press("Enter")

    guide.get_by_role("button", name="Open QC Layouts Well", exact=True).click()
    layout = well.get_by_role("grid", name="Well-plate QC positions")
    vanquish = layout.get_by_role("row").filter(has_text="Vanquish_54")
    position = vanquish.get_by_role("gridcell", name="QC01", exact=True).first
    expect(position.get_by_text("QC01")).to_have_attribute("title", re.compile("Unresolved reference"))
    position.dblclick()
    choices = layout.get_by_role("combobox", name="Edit Sample ID")
    expect(choices.get_by_role("option", name="DraftQC", exact=True)).to_have_count(1)
    expect(choices.get_by_role("option", name="pooledQC", exact=True)).to_have_count(0)
    choices.select_option("DraftQC")
    expect(layout.get_by_role("gridcell", name="DraftQC", exact=True)).to_be_visible()


def test_editor_position_dropdown_uses_a_new_sampler_from_draft_toml(page: Page, preview_url: str):
    page.goto(preview_url)
    page.get_by_role("button", name="Position", exact=True).click()
    source = page.request.get(f"{preview_url}api/bootstrap").json()["toml"]["samplers"]
    field = page.get_by_role("textbox", name="Samplers TOML")
    field.fill(f'{source}\n[DraftSampler]\nsampler_type = "well"\ntrays = ["B"]\nposition_fun = "string_concat"\n')

    mappings = page.get_by_role("grid", name="Sampler and plate layouts")
    mappings.get_by_role("gridcell", name="Vanquish", exact=True).first.dblclick()
    sampler = mappings.get_by_role("combobox", name="Edit Sampler")
    sampler.select_option("DraftSampler")
    expect(mappings.get_by_role("gridcell", name="DraftSampler", exact=True)).to_be_visible()


def test_editor_toml_reference_choices_are_scoped_and_undoable(page: Page, preview_url: str):
    page.goto(preview_url)
    page.get_by_role("button", name="Queue Patterns", exact=True).click()
    field = page.get_by_role("textbox", name="Queue patterns TOML")
    field.fill("[Proteomics.draft]\nstart = []")
    field.press("ArrowLeft")
    page.get_by_role("button", name="Choose reference", exact=True).click()
    choices = page.get_by_role("listbox")
    expect(choices.get_by_role("option", name="pooledQC", exact=True)).to_have_count(0)
    choices.get_by_role("option", name="QC01", exact=True).click()
    expect(field).to_contain_text('start = ["QC01"]')
    field.press("ControlOrMeta+z")
    expect(field).to_contain_text("start = []")


def test_editor_default_pattern_choices_match_the_sampler_qc_layouts(page: Page, preview_url: str):
    page.goto(preview_url)
    page.get_by_role("button", name="Instrument Config", exact=True).click()
    table = page.get_by_role("grid", name="Instrument and sampler defaults")
    tips = table.get_by_role("row").filter(has_text="ASTRAL_1").filter(has_text="Evosep")
    tips.get_by_role("gridcell", name="evosep_qc", exact=True).dblclick()

    patterns = table.get_by_role("combobox", name="Edit Default pattern")
    expect(patterns.get_by_role("option", name="evosep_qc", exact=True)).to_have_count(1)
    expect(patterns.get_by_role("option", name="standard", exact=True)).to_have_count(0)
    expect(patterns.get_by_role("option", name="no_layout", exact=True)).to_have_count(0)


def test_editor_creates_missing_sample_and_returns_to_the_filtered_row(page: Page, preview_url: str):
    page.goto(preview_url)
    page.get_by_role("button", name="Samples", exact=True).click()
    samples = page.get_by_role("grid", name="Sample types")
    samples.get_by_role("row").filter(has_text="autoQC01").get_by_role("gridcell", name="QC01", exact=True).dblclick()
    name = samples.get_by_role("textbox", name="Edit Sample ID")
    name.fill("RenamedQC01")
    name.press("Enter")

    page.get_by_role("button", name="QC Layouts Well", exact=True).click()
    layout = page.get_by_role("grid", name="Well-plate QC positions")
    sample_filter = layout.get_by_label("Filter Sample ID", exact=True)
    sample_filter.press_sequentially("QC01")
    expect(layout.get_by_role("gridcell", name="QC02", exact=True)).to_have_count(0)
    sort = layout.get_by_role("columnheader").filter(has_text="Plate layout")
    sort.get_by_text("Plate layout", exact=True).click()
    expect(sort).to_have_attribute("aria-sort", "ascending")
    origin = layout.get_by_role("row").filter(has_text="MClass_48")
    origin.get_by_role("gridcell", name="QC01", exact=True).focus()
    origin.get_by_role("combobox", name="Edit Sample ID").press("Tab")
    create = origin.get_by_role("button", name="Create missing entry")
    expect(create).to_be_focused()
    create.press("Enter")

    volume = samples.get_by_role("textbox", name="Edit Volume (µL)")
    expect(volume).to_be_focused()
    volume.fill("2")
    volume.press("Enter")
    new_row = samples.get_by_role("row").filter(has=page.get_by_role("gridcell", name="QC01", exact=True))
    new_row = new_row.filter(has=page.get_by_role("gridcell", name="Proteomics", exact=True))
    new_row.locator('[tabulator-field="file_name_template"]').dblclick()
    template = samples.get_by_role("textbox", name="Edit Filename template")
    template.fill("{date}_QC01")
    template.press("Enter")

    page.get_by_role("button", name="Return to editing row").click()
    current = origin.get_by_role("combobox", name="Edit Sample ID")
    expect(current).to_be_focused()
    expect(current).to_have_value("QC01")
    expect(sample_filter).to_have_value("QC01")
    expect(sort).to_have_attribute("aria-sort", "ascending")
    expect(current.get_by_role("option", name="QC01 (unresolved)")).to_have_count(0)
    page.get_by_role("button", name="Validate", exact=True).click()
    expect(page.get_by_text("Configuration is valid.", exact=True)).to_be_visible()


def test_editor_creates_missing_toml_definition_and_returns_to_the_mapping(page: Page, preview_url: str):
    page.goto(preview_url)
    page.get_by_role("button", name="Position", exact=True).click()
    field = page.get_by_role("textbox", name="Samplers TOML")
    source = page.request.get(f"{preview_url}api/bootstrap").json()["toml"]["samplers"]
    field.fill(source.replace("[Vanquish]", "[FormerVanquish]"))

    mappings = page.get_by_role("grid", name="Sampler and plate layouts")
    origin = mappings.get_by_role("row").filter(has_text="Vanquish_54")
    missing = origin.get_by_role("gridcell", name="Vanquish", exact=True)
    missing.get_by_role("button", name="Create missing entry").click()
    expect(field).to_be_focused()
    expect(field).to_contain_text("[Vanquish]")
    page.keyboard.insert_text('sampler_type = "well"\ntrays = ["Y", "R", "G", "B"]\nposition_fun = "string_concat"\n')

    page.get_by_role("button", name="Return to editing row").click()
    sampler = origin.get_by_role("combobox", name="Edit Sampler")
    expect(sampler).to_be_focused()
    expect(sampler).to_have_value("Vanquish")
    expect(sampler.get_by_role("option", name="FormerVanquish", exact=True)).to_have_count(1)


def test_editor_returns_through_nested_reference_repairs(page: Page, preview_url: str):
    page.goto(preview_url)
    page.get_by_role("button", name="Samples", exact=True).click()
    samples = page.get_by_role("grid", name="Sample types")
    samples.get_by_role("row").filter(has_text="autoQC02").get_by_role("gridcell", name="QC02", exact=True).dblclick()
    name = samples.get_by_role("textbox", name="Edit Sample ID")
    name.fill("RenamedQC02")
    name.press("Enter")

    page.get_by_role("button", name="Instrument Config", exact=True).click()
    instruments = page.get_by_role("grid", name="Instrument and sampler defaults")
    astral = instruments.get_by_role("row").filter(has_text="ASTRAL_1").filter(has_text="Evosep")
    pattern = astral.get_by_role("gridcell", name="evosep_qc", exact=True)
    pattern.get_by_role("button", name="Open prerequisite").click()

    tips = page.get_by_role("grid", name="Tip-plate QC positions")
    tip = tips.get_by_role("row").filter(has_text="evosep_qc")
    tip.get_by_role("gridcell", name="QC02", exact=True).get_by_role("button", name="Create missing entry").click()
    expect(samples.get_by_role("textbox", name="Edit Volume (µL)")).to_be_focused()

    return_to_row = page.get_by_role("button", name="Return to editing row")
    return_to_row.click()
    expect(tip.get_by_role("combobox", name="Edit Sample ID")).to_be_focused()
    return_to_row.click()
    expect(astral.get_by_role("combobox", name="Edit Default pattern")).to_be_focused()
    expect(astral.get_by_role("combobox", name="Edit Default pattern")).to_have_value("evosep_qc")
    expect(return_to_row).to_have_count(0)


def test_editor_locates_toml_issue_and_preserves_cursor_and_undo(page: Page, preview_url: str):
    page.goto(preview_url)
    page.get_by_role("button", name="Queue Patterns", exact=True).click()
    toml = page.get_by_role("textbox", name="Queue patterns TOML", exact=True)
    page.get_by_label("Jump to section in Queue patterns TOML").select_option("Proteomics.standard")
    expect(toml).to_be_focused()
    toml.press("ControlOrMeta+End")
    toml.press("End")
    page.keyboard.insert_text("\n[bad")
    page.get_by_role("button", name="Validate", exact=True).click()
    issue = page.get_by_role("button", name=re.compile("Queue Patterns · Line"))
    expect(issue).to_be_visible()
    issue.click()
    expect(toml).to_be_focused()
    page.get_by_role("button", name="Samples", exact=True).click()
    page.get_by_role("navigation", name="Views").get_by_role("button", name=re.compile("^Queue Patterns")).click()
    toml.press("ControlOrMeta+z")
    expect(toml).not_to_contain_text("[bad")
    page.get_by_role("button", name="Validate", exact=True).click()
    expect(page.get_by_role("status").filter(has_text="Configuration is valid")).to_be_visible()


def test_editor_rows_can_be_undeleted_and_patterns_refresh_combinations(page: Page, preview_url: str):
    page.goto(preview_url)
    page.get_by_role("button", name="All Combinations", exact=True).click()
    before = page.get_by_text(re.compile(r"^\d+ configurations$")).inner_text()
    page.get_by_role("button", name="Queue Patterns", exact=True).click()
    toml = page.get_by_role("textbox", name="Queue patterns TOML", exact=True)
    toml.press("ControlOrMeta+End")
    toml.press("End")
    page.keyboard.insert_text("""
[Proteomics.ui_review_gui]
description = "UI review example"
run_QC_after_n_samples = 2
start = ["QC01"]
middle = ["QC01"]
end = ["QC01"]
""")
    page.get_by_role("button", name="Validate", exact=True).click()
    expect(page.get_by_role("status").filter(has_text="Configuration is valid")).to_be_visible()
    page.get_by_role("button", name="All Combinations", exact=True).click()
    expect(page.get_by_text(re.compile(r"^\d+ configurations$"))).not_to_have_text(before)
    page.get_by_role("button", name="Samples", exact=True).click()
    grid = page.get_by_role("grid", name="Sample types")
    sample = grid.get_by_role("row").filter(has_text="autoQC01").first
    sample.get_by_role("button", name=re.compile("^Delete row")).click()
    page.get_by_role("button", name="Undo delete", exact=True).click()
    expect(sample).to_be_visible()


@pytest.mark.parametrize(
    ("app_fixture", "title"),
    [
        ("local_url", "Queue Generator"),
        ("preview_url", "Configuration Editor"),
        pytest.param("portal_url", "Queue Generator", marks=pytest.mark.bfabric),
    ],
)
def test_header_shows_packaged_fgcz_logo_on_narrow_screens(
    page: Page, request: pytest.FixtureRequest, app_fixture: str, title: str
):
    page.set_viewport_size({"width": 390, "height": 844})
    page.goto(request.getfixturevalue(app_fixture))
    header = page.get_by_role("banner")
    expect(header.get_by_text(title, exact=True)).to_be_visible()
    logo = header.get_by_role("img", name="Functional Genomics Center Zurich (FGCZ)", exact=True)
    expect(logo).to_be_in_viewport()
    expect(logo).to_have_js_property("naturalWidth", 375)
    assert page.evaluate("document.documentElement.scrollWidth") <= 390
