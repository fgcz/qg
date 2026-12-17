"""Standalone queue scenarios from the original local browser suite."""

import csv
import json
import re
from pathlib import Path

import pytest
from playwright.sync_api import Page, expect

from qg.apps.integrations.example_params import read_example_params
from qg.apps.integrations.example_samples import read_example_sample_table
from tests.gui.queue_browser import choose, download, expect_plate_and_timeline, read_queue_csv, tab, vanquish


@pytest.mark.parametrize("source", ["uploaded CSV", "bundled table"])
def test_local_vial_table_generates_a_downloadable_queue(page: Page, local_url: str, source: str):
    _, csv_bytes = read_example_sample_table("vial_5x5")
    page.goto(local_url)
    if source == "uploaded CSV":
        page.get_by_label("Upload CSV or XLSX", exact=True).set_input_files(
            {"name": "vials.csv", "mimeType": "text/csv", "buffer": csv_bytes}
        )
    else:
        choose(page, "Bundled sample tables", "vial_5x5")
    choose(page, "Technology", "Proteomics")
    vanquish(page, mode="Vial")
    page.get_by_label("Date", exact=True).fill("2026-01-15")
    expect(page.get_by_label("Starting well", exact=True)).to_be_enabled()
    filename, path = download(page, "Download queue file")
    assert filename.endswith("_ASTRAL_1_40000.csv")
    expected = [row["sample_name"] for row in csv.DictReader(csv_bytes.decode().splitlines())]
    user_rows = [row for row in read_queue_csv(path) if row["Sample Name"] in expected]
    assert [row["Sample Name"] for row in user_rows] == expected
    assert all(row["File Name"].startswith("20260115_") for row in user_rows)


def test_local_plate_queue_shows_plate_map_and_timeline(page: Page, local_url: str):
    page.goto(local_url)
    choose(page, "Bundled sample tables", "plate_5x5")
    choose(page, "Technology", "Proteomics")
    vanquish(page)
    page.get_by_label("Date", exact=True).fill("2026-01-15")
    expect_plate_and_timeline(page)


def test_queue_tabs_go_straight_to_their_content(page: Page, local_url: str):
    page.goto(local_url)
    results = page.get_by_role("region", name="Queue results")
    expect(results.get_by_text("Upload a sample table, choose an example, or open a saved run.")).to_be_visible()
    expect(results.get_by_role("heading", name="Queue preview", exact=True)).to_have_count(0)

    choose(page, "Bundled sample tables", "plate_5x5")
    choose(page, "Technology", "Proteomics")
    vanquish(page)
    for title, content in [
        ("Queue preview", results.get_by_role("grid", name="Formatted queue")),
        ("Edit samples", results.get_by_text("25 of 25 included", exact=True)),
        ("Visualizations", results.get_by_role("combobox", name="View", exact=True)),
        ("Parameters", results.get_by_role("link", name="Download Parameters JSON")),
        ("Valid combinations", results.get_by_role("grid", name="Valid combinations")),
    ]:
        button = results.get_by_role("navigation", name="Views").get_by_role("button", name=title, exact=True)
        button.click()
        expect(button).to_have_attribute("aria-current", "page")
        expect(content).to_be_visible()
        expect(results.get_by_role("heading", name=title, exact=True)).to_have_count(0)


def test_bundled_replay_displays_read_only_settings_and_a_download(page: Page, local_url: str):
    page.goto(local_url)
    page.get_by_role("button", name="Saved run", exact=True).click()
    choose(page, "Bundled saved runs", "repro_proteomics_12")
    expect(page.get_by_role("heading", name="Reproducing a saved run")).to_be_visible()
    expect(page.get_by_label("Technology", exact=True)).to_have_count(0)
    expect(page.get_by_text("blocked_uniform", exact=True)).to_be_visible()
    expect(page.get_by_role("grid", name="Formatted queue")).to_be_visible()
    expect(page.get_by_role("link", name="Download queue file")).to_be_visible()
    expect(page.get_by_role("alert")).to_have_count(0)


@pytest.mark.parametrize("replay, queue_type", [(False, "Plate"), (True, "Vial")])
def test_parameters_show_summary_and_fold_read_only_json(page: Page, local_url: str, replay: bool, queue_type: str):
    page.goto(local_url)
    if replay:
        page.get_by_role("button", name="Saved run", exact=True).click()
        choose(page, "Bundled saved runs", "repro_proteomics_12")
    else:
        choose(page, "Bundled sample tables", "plate_5x5")
        choose(page, "Technology", "Proteomics")
        vanquish(page)
    expect(page.get_by_role("grid", name="Formatted queue")).to_be_visible()
    tab(page, "Parameters")

    results = page.get_by_role("region", name="Queue results")
    expect(results.get_by_text("ASTRAL_1", exact=True)).to_be_visible()
    expect(results.get_by_text(queue_type, exact=True)).to_be_visible()
    expect(results.get_by_text("Sample injections", exact=True)).to_have_count(0)
    viewer = results.get_by_role("textbox", name="Parameters JSON")
    expect(viewer).to_have_attribute("aria-readonly", "true")
    technology = viewer.locator(".tok-string").and_(viewer.get_by_text('"Proteomics"', exact=True))
    expect(technology.first).to_be_visible()
    results.locator('.cm-foldGutter [title="Fold line"]').first.click()
    expect(technology).to_have_count(0)
    viewer.locator('.cm-foldPlaceholder[title="unfold"]').click()
    expect(technology.first).to_be_visible()

    filename, path = download(page, "Download Parameters JSON")
    expect(results.get_by_text(filename, exact=True)).to_be_visible()
    payload = json.loads(path.read_text())
    assert payload["parameters"]["queue_type"] == queue_type
    assert payload["parameters"]["instrument"] == "ASTRAL_1"
    assert payload["resolved_config"]


def test_parameter_counts_include_calibration_standards(page: Page, local_url: str):
    page.goto(local_url)
    choose(page, "Bundled sample tables", "plate_5x5")
    choose(page, "Technology", "Metabolomics")
    vanquish(page, "EXPLORIS_3")
    choose(page, "QC layout", "cal_series")
    choose(page, "Pattern", "cal_series")
    for level in range(1, 8):
        page.get_by_label(f"Level {level}", exact=True).fill(str(level))
    tab(page, "Parameters")

    expect(page.locator('dl[aria-label="Queue statistics"]:visible > div')).to_have_text(
        [
            "Total injections 308",
            "Samples 25",
            "Sample injections 50",
            "QC injections 170",
            "Blank injections 60",
            "Standard injections 28",
        ],
        use_inner_text=True,
    )


def test_parameter_counts_distinguish_samples_from_dual_polarity_injections(page: Page, local_url: str):
    page.goto(local_url)
    page.get_by_role("button", name="Saved run", exact=True).click()
    choose(page, "Bundled saved runs", "lipidomics_standard")
    tab(page, "Parameters")

    expect(page.locator('dl[aria-label="Queue statistics"]:visible > div')).to_have_text(
        [
            "Total injections 60",
            "Samples 12",
            "Sample injections 24",
            "QC injections 24",
            "Blank injections 12",
            "Standard injections 0",
        ],
        use_inner_text=True,
    )


def test_uploaded_replay_uses_its_embedded_output_format(page: Page, local_url: str, tmp_path: Path):
    _, run = read_example_params("repro_proteomics_12")
    marker = "embedded-only-marker"
    run.resolved_config.output_format.columns["Config Source"] = f"literal:{marker}"
    params_path = tmp_path / "embedded-config-params.json"
    params_path.write_text(run.model_dump_json())

    page.goto(local_url)
    page.get_by_role("button", name="Saved run", exact=True).click()
    page.get_by_label("Upload Parameters JSON", exact=True).set_input_files(params_path)
    _, path = download(page, "Download queue file")
    assert "Config Source" in path.read_text()
    assert marker in path.read_text()
    expect(page.get_by_role("alert")).to_have_count(0)


def test_invalid_settings_disable_export_without_switching_tabs(page: Page, local_url: str):
    page.goto(local_url)
    choose(page, "Bundled sample tables", "plate_5x5")
    choose(page, "Technology", "Proteomics")
    vanquish(page)
    choose(page, "Starting tray", "R")
    volume = page.get_by_label("Sample volume (µL)", exact=True)
    expect(volume).to_have_value("1")
    output = page.get_by_role("link", name="Download queue file", exact=True)
    expect(output).to_be_visible()
    tab(page, "Visualizations")
    volume.fill("-1")
    expect(volume).to_have_attribute("aria-invalid", "true")
    expect(page.get_by_role("button", name="Visualizations", exact=True)).to_have_attribute("aria-current", "page")
    tab(page, "Queue preview")
    expect(output).to_have_count(0)
    volume.fill("0.5")
    expect(volume).to_have_attribute("aria-invalid", "false")
    _, path = download(page, "Download queue file")
    rows = read_queue_csv(path)
    samples = [row for row in rows if row["Sample Name"].startswith("P")]
    assert len(samples) == 25
    assert all(float(row["Inj Vol"]) == 0.5 and row["Position"].startswith("R:") for row in samples)
    volume.fill("")
    expect(page.get_by_text("Using configured volume · 2 µL", exact=True)).to_be_visible()
    page.get_by_role("checkbox", name="Positive", exact=True).uncheck()
    expect(page.get_by_text("Select at least one polarity.", exact=True)).to_be_visible()
    expect(output).to_have_count(0)
    page.get_by_role("checkbox", name="Positive", exact=True).check()
    _, path = download(page, "Download queue file")
    default_samples = [row for row in read_queue_csv(path) if row["Sample Name"].startswith("P")]
    assert len(default_samples) == 25
    assert {float(row["Inj Vol"]) for row in default_samples} == {2.0}


def test_incomplete_plate_upload_prompts_before_assigning_vials(page: Page, local_url: str):
    page.goto(local_url)
    page.get_by_label("Upload CSV or XLSX", exact=True).set_input_files(
        {
            "name": "incomplete.csv",
            "mimeType": "text/csv",
            "buffer": b"sample_id,sample_name,container_id,grid_position\n1,test,10,A1\n",
        }
    )
    expect(page.get_by_role("alert").filter(has_text="missing plate_id")).to_be_visible()
    expect(page.get_by_role("link", name="Download queue file", exact=True)).to_have_count(0)
    page.get_by_role("button", name="Use as vials", exact=True).click()
    expect(page.get_by_text("incomplete.csv · 1 samples", exact=True)).to_be_visible()
    expect(page.get_by_label("Queue type", exact=True)).to_have_value("Vial")


def test_local_replay_restores_draft_settings_and_visualization(page: Page, local_url: str):
    page.goto(local_url)
    choose(page, "Bundled sample tables", "plate_5x5")
    page.get_by_role("button", name="Use recommended settings", exact=True).click()
    expect(page.get_by_label("Instrument", exact=True)).to_have_value("ASTRAL_1")
    page.get_by_label("Queue name", exact=True).fill("draft-before-replay")
    expect_plate_and_timeline(page)
    choose(page, "Color by", "QC cadence")
    tab(page, "Parameters")
    tab(page, "Visualizations")
    expect(page.get_by_label("View", exact=True)).to_have_value("Acquisition timeline")
    expect(page.get_by_label("Color by", exact=True)).to_have_value("QC cadence")

    page.get_by_role("button", name="Saved run", exact=True).click()
    choose(page, "Bundled saved runs", "repro_proteomics_12")
    expect(page.get_by_role("link", name="Download queue file")).to_be_visible()
    expect(page.get_by_label("Bundled sample tables")).to_have_count(0)
    page.get_by_role("button", name="Exit replay", exact=True).click()
    expect(page.get_by_label("Queue name", exact=True)).to_have_value("draft-before-replay")
    expect(page.get_by_label("Bundled sample tables")).to_have_value("plate_5x5")


def test_reshuffle_is_explicit_and_invalid_sample_upload_can_be_replaced(page: Page, local_url: str):
    from tests.gui.queue_browser import parameters

    page.goto(local_url)
    page.get_by_label("Upload CSV or XLSX", exact=True).set_input_files(
        {
            "name": "broken.csv",
            "mimeType": "text/csv",
            "buffer": b"unrelated\n1\n",
        }
    )
    expect(page.get_by_role("alert")).to_be_visible()
    choose(page, "Bundled sample tables", "vial_5x5")
    page.get_by_role("button", name="Use recommended settings").click()
    choose(page, "Randomization", "random")
    before = parameters(page)
    page.get_by_label("Sample volume (µL)", exact=True).fill("2.5")
    edited = parameters(page)
    assert before["parameters"]["seed"] == edited["parameters"]["seed"]
    assert before["parameters"]["queue_name"] == edited["parameters"]["queue_name"]
    page.get_by_role("button", name="Reshuffle", exact=True).click()
    shuffled = parameters(page)
    assert shuffled["parameters"]["seed"] != edited["parameters"]["seed"]


def test_narrow_queue_workspace_can_reach_results_without_page_overflow(page: Page, local_url: str):
    page.set_viewport_size({"width": 390, "height": 844})
    page.goto(local_url)
    choose(page, "Bundled sample tables", "vial_5x5")
    page.get_by_role("button", name="Use recommended settings").click()
    page.get_by_role("button", name="Collapse input").click()
    page.get_by_role("link", name="Jump to results").press("Enter")
    expect(page.get_by_role("region", name="Queue results")).to_be_focused()
    expect(page.get_by_role("grid", name="Formatted queue")).to_be_visible()
    assert page.evaluate("document.documentElement.scrollWidth") <= 390
    page.get_by_role("button", name="Show queue settings").click()
    expect(page.get_by_label("Technology", exact=True)).to_be_visible()


def test_plot_well_lists_all_associated_injections(page: Page, local_url: str):
    page.goto(local_url)
    choose(page, "Bundled sample tables", "plate_5x5")
    page.get_by_role("button", name="Use recommended settings").click()
    tab(page, "Visualizations")
    chart = page.locator('.chart[data-rendered="plate"]')
    expect(chart).to_be_visible()
    choose(page, "Focus tray", "B")
    expect(chart).to_be_visible()
    chosen = chart.evaluate("""plot => {
        const mark = plot.data.find(trace => trace.customdata?.length).customdata[0]
        plot.emit('plotly_click', {points: [{customdata: mark}]})
        return mark
    }""")
    rows = page.get_by_role("grid", name="Chart injections")
    expect(rows).to_be_visible()
    expect(rows.get_by_role("gridcell", name=chosen[1], exact=True).first).to_be_visible()


def test_filtered_sample_actions_and_apply_combination_keep_their_scope(page: Page, local_url: str):
    page.goto(local_url)
    choose(page, "Bundled sample tables", "vial_5x5")
    page.get_by_role("button", name="Use recommended settings").click()
    tab(page, "Edit samples")
    samples = page.get_by_role("grid", name="Sample selection", exact=True)
    samples.get_by_label("Filter Sample ID", exact=True).press_sequentially("100001")
    page.get_by_role("button", name="Exclude filtered samples").click()
    expect(page.get_by_text("24 of 25 included", exact=True)).to_be_visible()
    page.get_by_role("button", name="Include filtered samples").click()
    expect(page.get_by_text("25 of 25 included", exact=True)).to_be_visible()

    tab(page, "Valid combinations")
    grid = page.get_by_role("grid", name="Valid combinations")
    pattern = grid.get_by_label("Filter Pattern name", exact=True)
    pattern.press_sequentially("simple_clean")
    grid.get_by_role("button", name=re.compile("^Apply Proteomics .* Vial .* simple_clean$")).first.click()
    page.get_by_role("button", name="Apply settings", exact=True).click()
    expect(page.get_by_label("Pattern", exact=True)).to_have_value("simple_clean")
    expect(pattern).to_have_value("simple_clean")
